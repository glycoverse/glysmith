# Step: ROC Analysis

Perform ROC analysis using
[`glystats::gly_roc()`](https://glycoverse.github.io/glystats/reference/gly_roc.html),
extract top 10 variables with highest AUC, and plot ROC curves for these
variables using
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

- plot_width:

  Width of the plot in inches. Default is 5.

- plot_height:

  Height of the plot in inches. Default is 5.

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

Data required:

- `exp`: The experiment to perform ROC analysis on

Tables generated:

- `roc_auc`: A table containing the ROC AUC values for all variables

Plots generated:

- `roc_curves`: ROC curves for the top 10 variables

## See also

[`glystats::gly_roc()`](https://glycoverse.github.io/glystats/reference/gly_roc.html),
[`glyvis::plot_roc()`](https://glycoverse.github.io/glyvis/reference/plot_roc.html)

## Examples

``` r
step_roc()
#> <step "step_roc()"> ROC analysis
```
