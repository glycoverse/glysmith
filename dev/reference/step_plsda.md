# Step: Partial Least Squares Discriminant Analysis (PLS-DA)

Perform PLS-DA using
[`glystats::gly_plsda()`](https://glycoverse.github.io/glystats/reference/gly_plsda.html)
and plot it with
[`glyvis::plot_plsda()`](https://glycoverse.github.io/glyvis/reference/plot_plsda.html).
PLS-DA is a supervised method that finds components maximizing
covariance between predictors and the response variable (group
membership). The upstream step supplies the experiment.

## Usage

``` r
step_plsda(
  .upstream = NULL,
  ...,
  ncomp = 2,
  scale = TRUE,
  plot_width = 5,
  plot_height = 5,
  group_col = "group",
  add_info = TRUE,
  log_transform = NULL,
  groups = NULL,
  label = FALSE,
  add_ellipse = FALSE,
  point_size = 2,
  alpha = 0.8,
  top_n = NULL,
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

- ncomp:

  Number of components to include. Default is 2.

- scale:

  Logical indicating whether to scale the data. Default is TRUE.

- plot_width:

  Width of plots in inches. Default is 5.

- plot_height:

  Height of plots in inches. Default is 5.

- group_col:

  A character string specifying the column name in sample information
  that contains group labels. Default is "group".

- add_info:

  A logical value. If TRUE (default), sample and variable information
  from the experiment will be added to the result tibbles. If FALSE,
  only the PLS-DA results are returned.

- log_transform:

  `NULL` (default) uses `metadata(exp)$scale` to avoid logging data
  twice. `TRUE` requests the method's log transformation for raw data;
  if the input is already on `"log"`, `"log2"`, `"log10"`, or `"logx"`,
  it warns and uses the supplied values unchanged. `FALSE` always uses
  the supplied values unchanged. This argument must be named when it
  follows `...`.

- groups:

  Optional sample-named vector for plot colors. By default the scores
  use the model's grouping column.

- label:

  Whether to label samples in scores plots or variables in loadings
  plots. Defaults to `FALSE`.

- add_ellipse:

  Whether to add group ellipses to scores plots.

- point_size, alpha:

  Point size and opacity for scores plots.

- top_n:

  Number of variables to retain in loadings or VIP plots. `NULL` retains
  all variables; a positive integer selects the largest squared loading
  norms or VIP scores, respectively.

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

## Details

Two-dimensional scores and loadings require the second plotted component
in the fit. Variance and VIP plots also support one-component fits.

## See also

[`glystats::gly_plsda()`](https://glycoverse.github.io/glystats/reference/gly_plsda.html),
[`glyvis::plot_plsda()`](https://glycoverse.github.io/glyvis/reference/plot_plsda.html)

## Examples

``` r
step_plsda()
#> <step "step_plsda()"> Partial least squares discriminant analysis
step_plsda(ncomp = 3)
#> <step "step_plsda(ncomp = 3)"> Partial least squares discriminant analysis
```
