# Step: Volcano Plot

Create a volcano plot from DEA results using
[`glyvis::plot_volcano()`](https://glycoverse.github.io/glyvis/reference/plot_volcano.html).

This step requires one of the DEA steps to be run:

- [`step_dea_limma()`](https://glycoverse.github.io/glysmith/dev/reference/step_dea_limma.md)
  (multi-group comparison is also supported)

- [`step_dea_ttest()`](https://glycoverse.github.io/glysmith/dev/reference/step_dea_ttest.md)

- [`step_dea_wilcox()`](https://glycoverse.github.io/glysmith/dev/reference/step_dea_wilcox.md)

The step skips results fitted on `"logx"` coordinates, including
[`step_coda()`](https://glycoverse.github.io/glysmith/dev/reference/step_coda.md)
output, because the x-axis requires abundance fold changes.

## Usage

``` r
step_volcano(
  .upstream = NULL,
  ...,
  log2fc_cutoff = 1,
  p_cutoff = 0.05,
  p_col = "p_adj",
  plot_width = 5,
  plot_height = 6,
  label = FALSE,
  point_size = 1.5,
  alpha = 0.7,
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

- log2fc_cutoff:

  The log2 fold change cutoff. Defaults to 1.

- p_cutoff:

  The p-value cutoff. Defaults to 0.05.

- p_col:

  The column name for p-value. Defaults to "p_adj". Can also be "p_val"
  (raw p-values without multiple testing correction).

- plot_width:

  Width of the plot in inches. Default is 5.

- plot_height:

  Height of the plot in inches. Default is 6.

- label:

  Use `TRUE` to label points, `FALSE` (default) for no labels, or a
  character vector to label only specific IDs. Other points remain
  visible. When the selected hits leave room between the fold-change
  guides, their labels use that space with leaders to the points.
  Otherwise labels are placed locally. Crowded labels can be omitted by
  ggrepel. For 2 to 12 labels, long IDs may be numbered in the panel
  with a key in the caption. The original IDs are preserved in the data.

- point_size, alpha:

  Point size and opacity.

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

- `dea_res`: The DEA results from
  [`glystats::gly_limma()`](https://glycoverse.github.io/glystats/reference/gly_limma.html)

Plots generated:

- `volcano`: A volcano plot

## See also

[`glyvis::plot_volcano()`](https://glycoverse.github.io/glyvis/reference/plot_volcano.html)

## Examples

``` r
step_volcano()
#> <step "step_volcano()"> Volcano plot
step_volcano(log2fc_cutoff = 2)
#> <step "step_volcano(log2fc_cutoff = 2)"> Volcano plot
```
