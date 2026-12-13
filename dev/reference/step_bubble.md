# Plot effect size and significance from a fitted analysis

Connect to a differential, set, linear model, Cox or correlation fit.
[`glyvis::plot_bubble()`](https://glycoverse.github.io/glyvis/reference/plot_bubble.html)
shows up to ten rows by default. Set `variables` to select identifiers
explicitly. Choose `p_col = "p_val"` when fitting without multiple
testing adjustment.

## Usage

``` r
step_bubble(
  .upstream = NULL,
  ...,
  variables = NULL,
  p_col = "p_adj",
  title = NULL,
  width = NULL,
  height = NULL,
  fontsize = 9,
  family = "sans",
  palette = NULL,
  plot_width = 7,
  plot_height = 5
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

- variables:

  Character vector of unique fitted IDs to display, in top-to-bottom
  order. Use set IDs for a set test, and variable or sample IDs for
  correlation, depending on how it was fit. A correlation pair is
  included once if either endpoint matches; it is ordered by the first
  matching ID. All terms or contrasts for a selected variable are
  retained. `NULL` (the default) displays up to ten rows with the
  smallest plotted p-values, preserving input order for ties. Explicit
  selection is not limited to ten rows.

- p_col:

  Plot supplied adjusted p-values (`"p_adj"`, the default) or explicitly
  request unadjusted p-values (`"p_val"`). If adjusted p-values were not
  computed, request `"p_val"`. The plot does not adjust p-values.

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

  Color vector. Unsigned plots use the first color, or the default
  glyvis blue. Signed plots accept colors for `"Negative"`, `"Zero"` and
  `"Positive"`; an unnamed palette follows this order. Defaults are
  orange, glyvis blue, and dark blue, respectively. Missing effects use
  the default glyvis blue. All points use alpha 0.3.

- plot_width, plot_height:

  Export dimensions in inches.

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Examples

``` r
blueprint(step_dea_limma() |> step_bubble())
#> Blueprint (root accepts exp)
#> └─ node_1  step_dea_limma() (contrast)
#>   └─ node_2  step_bubble() (terminal)
```
