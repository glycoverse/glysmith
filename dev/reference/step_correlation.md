# Step: Correlation Analysis

Perform pairwise correlation analysis using
[`glystats::gly_cor()`](https://glycoverse.github.io/glystats/reference/gly_cor.html)
and visualize the correlation matrix using
[`glyvis::plot_corrplot()`](https://glycoverse.github.io/glyvis/reference/plot_corrplot.html).
This step calculates correlation coefficients and p-values for all pairs
of variables or samples. The upstream step supplies the experiment.

## Usage

``` r
step_correlation(
  .upstream = NULL,
  ...,
  on = "variable",
  on_cor = on,
  method = c("pearson", "spearman"),
  p_adj_method = "BH",
  plot_width = 7,
  plot_height = 7,
  log_transform = NULL,
  label = FALSE,
  digits = 2,
  triangle = "lower",
  show_names = NULL,
  na_col = "#C2C9CF",
  raster = NULL,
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

- on:

  A character string specifying what to correlate. Either "variable"
  (default) to correlate variables/features, or "sample" to correlate
  samples.

- on_cor:

  Compatibility name for `on`. Supply only one of the two.

- method:

  A character string indicating which correlation coefficient is to be
  computed. One of "pearson" (default) or "spearman".

- p_adj_method:

  A character string specifying the method to adjust p-values. See
  `p.adjust.methods` for available methods. Default is "BH". If NULL, no
  adjustment is performed.

- plot_width, plot_height:

  Export dimensions in inches. Omitted dimensions start at 7 inches and
  expand to fit the matrix, labels and legends.

- log_transform:

  `NULL` (default) uses `metadata(exp)$scale` to avoid logging data
  twice. `TRUE` requests the method's log transformation for raw data;
  if the input is already on `"log"`, `"log2"`, `"log10"`, or `"logx"`,
  it warns and uses the supplied values unchanged. `FALSE` always uses
  the supplied values unchanged. This argument must be named when it
  follows `...`.

- label:

  Whether to display correlation coefficients in cells.

- digits:

  Number of decimal places for coefficient labels.

- triangle:

  Part of the matrix to display: `"lower"` (default), `"upper"`, or
  `"full"`. Colors always span -1 to 1.

- show_names:

  Show row and column IDs. `NULL` displays names for up to 40 variables.
  Only tick labels are hidden on larger matrices.

- na_col:

  Color for missing values.

- raster:

  Draw cells as a raster. `NULL` uses a raster above 10,000 cells. Set
  to `FALSE` for vector tiles at any size. Text and trees remain vector
  elements on vector devices.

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

[`glystats::gly_cor()`](https://glycoverse.github.io/glystats/reference/gly_cor.html),
[`glyvis::plot_corrplot()`](https://glycoverse.github.io/glyvis/reference/plot_corrplot.html)

## Examples

``` r
step_correlation()
#> <step "step_correlation()"> Correlation analysis
step_correlation(on = "sample", method = "spearman")
#> <step "step_correlation(on = \"sample\", method = \"spearman\")"> Correlation
#> analysis
```
