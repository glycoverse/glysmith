# Step: ROC Analysis

Fit
[`glystats::gly_roc()`](https://glycoverse.github.io/glystats/reference/gly_roc.html)
once and plot either the highest-AUC curves or a ranked AUC dot plot
with
[`glyvis::plot_roc()`](https://glycoverse.github.io/glyvis/reference/plot_roc.html).

This step requires `exp` (experiment data).

## Usage

``` r
step_roc(
  .upstream = NULL,
  ...,
  pos_class = NULL,
  plot_width = 5,
  plot_height = 5,
  group_col = "group",
  add_info = TRUE,
  log_transform = NULL,
  type = "roc",
  auc_cutoff = 0.5,
  top_n = NULL,
  show_auc = TRUE,
  show_ci = NULL,
  title = NULL,
  width = NULL,
  height = NULL,
  fontsize = 9,
  family = "sans",
  palette = NULL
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

- pos_class:

  A character string specifying which group level should be treated as
  the positive class. If `NULL` (default), the second level
  (alphabetically) will be used as the positive class.

- plot_width, plot_height:

  Export dimensions in inches. Omitted dimensions start at 5 inches and
  expand to fit the plot and legend.

- group_col:

  A character string specifying the column name of the grouping variable
  in the sample information. Default is `"group"`. The grouping variable
  must have exactly 2 levels for binary classification.

- add_info:

  A logical value. If TRUE (default), variable information from the
  experiment will be added to the result tibbles. If FALSE, only the ROC
  analysis results are returned.

- log_transform:

  `NULL` (default) uses `metadata(exp)$scale` to avoid logging data
  twice. `TRUE` requests the method's log transformation for raw data;
  if the input is already on `"log"`, `"log2"`, `"log10"`, or `"logx"`,
  it warns and uses the supplied values unchanged. `FALSE` always uses
  the supplied values unchanged. This argument must be named when it
  follows `...`.

- type:

  Use `"roc"` (default) for curves with optional `show_auc`, or
  `"dotplot"` for a ranked plot with `auc_cutoff`, `top_n` and
  `show_ci`.

- auc_cutoff:

  Highlight dot plot estimates at or above this AUC.

- top_n:

  Number of variables to retain when `type = "dotplot"`. `NULL` retains
  all variables; a positive integer selects the largest AUC values. Does
  not affect ROC curves.

- show_auc:

  Include the supplied area under the curve in each curve's legend
  label. Defaults to `TRUE`.

- show_ci:

  Draw 95% confidence intervals on dot plots where both `auc_ci_low` and
  `auc_ci_high` are available. `NULL` draws intervals when there is at
  least 3 mm per variable. `TRUE` always draws supplied intervals and
  `FALSE` hides them. All estimates remain visible.

- title:

  Optional plot title. Long strings wrap to fit the plot width.

- width, height:

  Plot-area dimensions in millimetres, per panel for faceted boxplots.
  `NULL` selects a size for the plot type and data density. Use `NA` to
  fit the available device. Allow extra page space for axes, captions
  and legends.

- fontsize:

  Base text size in points. Defaults to 9.

- family:

  Font family. Defaults to `"sans"`.

- palette:

  A named colour vector maps groups to fixed colours across plots and
  subsets. Unnamed palettes follow factor order. `NULL` uses
  [`glyvis_palette()`](https://glycoverse.github.io/glyvis/reference/theme_glyvis.html).
  Groups with the same factor levels keep their colours even when a
  level is absent. Blue and vermilion encode negative and positive
  effects. Standardized heatmaps and correlations use a zero-centred
  diverging scale. Unstandardized heatmaps use a sequential scale.
  Single-series plots use the first colour.

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Details

Data required:

- `exp`: The experiment to perform ROC analysis on

Tables generated:

- `roc_auc`: A table containing the ROC AUC values for all variables

Plots generated:

- `roc_curves`: ROC curves for up to 10 variables with the highest AUC.

- `roc_dotplot`: AUC estimates for all variables or the requested
  `top_n`. Plot selection leaves the full `roc_auc` table unchanged.

## See also

[`glystats::gly_roc()`](https://glycoverse.github.io/glystats/reference/gly_roc.html),
[`glyvis::plot_roc()`](https://glycoverse.github.io/glyvis/reference/plot_roc.html)

## Examples

``` r
step_roc()
#> <step "step_roc()"> ROC analysis
step_roc(type = "dotplot", top_n = 15, show_ci = TRUE)
#> <step "step_roc(type = \"dotplot\", top_n = 15, show_ci = TRUE)"> ROC analysis
```
