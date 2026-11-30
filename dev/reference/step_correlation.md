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

- plot_width:

  Width of the plot in inches. Default is 7.

- plot_height:

  Height of the plot in inches. Default is 7.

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

- title:

  Optional plot title. Defaults to `NULL`.

- width, height:

  Plot-area dimensions in millimetres. `NULL` uses the tidyplots
  defaults (50 by 50 mm); `NA` fills the available graphics device.
  These are not export-page dimensions.

- fontsize:

  Base text size in points. Defaults to 9.

- family:

  Font family. Defaults to `"sans"`.

- palette:

  Color vector. A named vector maps group names to fixed colors across
  plots and subsets; unnamed palettes follow factor order. `NULL` uses
  tidyplots palettes. Heatmaps and correlation plots use the blue,
  near-white, and red anchors of `colors_diverging_BuRd`. Volcano plots
  use grey for points that do not meet both cutoffs. Other plots use the
  tidyplots defaults for discrete and continuous values.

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
