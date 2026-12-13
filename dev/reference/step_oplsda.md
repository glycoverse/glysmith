# Step: Orthogonal Partial Least Squares Discriminant Analysis (OPLS-DA)

Perform OPLS-DA using
[`glystats::gly_oplsda()`](https://glycoverse.github.io/glystats/reference/gly_oplsda.html)
and plot it with
[`glyvis::plot_oplsda()`](https://glycoverse.github.io/glyvis/reference/plot_oplsda.html).
OPLS-DA separates variation into predictive (related to group) and
orthogonal (unrelated) components. This step only works with binary
classification (exactly 2 groups). The upstream step supplies the
experiment.

## Usage

``` r
step_oplsda(
  .upstream = NULL,
  ...,
  pred_i = 1,
  ortho_i = NA,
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
  y_type = "o1",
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

- pred_i:

  Number of predictive components to include. Default is 1.

- ortho_i:

  Number of orthogonal components to include. Default is NA (automatic).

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
  only the OPLS-DA results are returned.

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

  Use `TRUE` to label points, `FALSE` (default) for no labels, or a
  character vector to label only specific IDs. Other points remain
  visible. Crowded labels can be omitted by ggrepel. For 2 to 12 labels,
  long IDs may be numbered in the panel with a key in the caption. The
  original IDs are preserved in the data.

- add_ellipse:

  Whether to add group ellipses to scores plots.

- point_size, alpha:

  Point size and opacity for scores and S-plots.

- top_n:

  Number of variables to retain in loadings or VIP plots. `NULL` retains
  all variables; a positive integer selects the largest squared loading
  norms or VIP scores, respectively.

- y_type:

  What to plot on the y-axis when `type` is "scores" or "loadings".
  Either "p2" or "o1". Defaults to "o1".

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

Two-dimensional scores and loadings require the second plotted component
in the fit. Variance and VIP plots also support one-component fits.
`label` can mix sample IDs for the scores and variable IDs for the
loading arrows retained by `top_n`.

## See also

[`glystats::gly_oplsda()`](https://glycoverse.github.io/glystats/reference/gly_oplsda.html),
[`glyvis::plot_oplsda()`](https://glycoverse.github.io/glyvis/reference/plot_oplsda.html)

## Examples

``` r
step_oplsda()
#> <step "step_oplsda()"> Orthogonal partial least squares discriminant analysis
step_oplsda(pred_i = 1, ortho_i = 1)
#> <step "step_oplsda(pred_i = 1, ortho_i = 1)"> Orthogonal partial least squares
#> discriminant analysis
```
