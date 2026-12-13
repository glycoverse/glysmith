# Step: Significant Variables Boxplot

Create boxplots for the most significant variables from DEA analysis
using
[`glyvis::plot_boxplot()`](https://glycoverse.github.io/glyvis/reference/plot_boxplot.html).
The function selects the top `n_top` variables with the lowest adjusted
p-values (raw p-values when adjustment is disabled) and plots their
expression values by sample group. The upstream step supplies the
experiment.

## Usage

``` r
step_sig_boxplot(
  .upstream = NULL,
  ...,
  n_top = 25,
  panel_width = 1.5,
  panel_height = 1.2,
  min_width = 5,
  min_height = 3,
  max_width = 14,
  max_height = 12,
  ncol = NULL,
  label_width = 24,
  scales = "free_y",
  log_transform = NULL,
  points = TRUE,
  point_position = "beside",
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

- n_top:

  Number of top significant variables to plot. Must be between 1 and 25
  (inclusive). Default is 25.

- panel_width, panel_height:

  Space to reserve per panel on the export page, in inches. The page
  expands to fit the rendered panels and axes, subject to the minimum
  and maximum dimensions below.

- min_width:

  Minimum plot width in inches. Default is 5.

- min_height:

  Minimum plot height in inches. Default is 3.

- max_width:

  Maximum plot width in inches. Default is 14.

- max_height:

  Maximum plot height in inches. Default is 12.

- ncol:

  Number of facet columns. `NULL` uses a near-square layout. The `width`
  and `height` arguments apply to each panel.

- label_width:

  Width used to wrap facet labels without truncation.

- scales:

  Facet axis scales, passed to
  [`ggplot2::facet_wrap()`](https://ggplot2.tidyverse.org/reference/facet_wrap.html).
  Defaults to `"free_y"`; use `"fixed"` for comparisons across facets.

- log_transform:

  `NULL` (default) uses recorded abundance scale metadata: raw values
  are transformed with `log2(x + 1e-6)`, while already logged values are
  unchanged. `FALSE` always uses the supplied values unchanged. `TRUE`
  requests the same transformation for raw values, but warns and is
  ignored for already logged values. This argument must be named after
  `...`.

- points:

  Whether to show observations as jittered points. Boxes show medians
  and quartiles with 1.5-IQR whiskers. Outliers are drawn separately
  only when `points = FALSE`. Points use reproducible horizontal jitter.
  Missing observations are omitted from both layers.

- point_position:

  Draw observations `"beside"` each box (default) to keep the median
  visible, or `"overlay"` them on the box.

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

## See also

[`glyvis::plot_boxplot()`](https://glycoverse.github.io/glyvis/reference/plot_boxplot.html)

## Examples

``` r
step_sig_boxplot()
#> <step "step_sig_boxplot()"> Significant variables boxplot
step_sig_boxplot(n_top = 12, point_position = "overlay")
#> <step "step_sig_boxplot(n_top = 12, point_position = \"overlay\")"> Significant
#> variables boxplot
```
