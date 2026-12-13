# Step: Heatmap

Create a heatmap plot using
[`glyvis::plot_heatmap()`](https://glycoverse.github.io/glyvis/reference/plot_heatmap.html).
The heatmap visualizes expression values across samples. The upstream
step supplies the experiment.

## Usage

``` r
step_heatmap(
  .upstream = NULL,
  ...,
  plot_width = 7,
  plot_height = 7,
  scale = "row",
  cluster_rows = TRUE,
  cluster_cols = TRUE,
  row_cluster_tree = TRUE,
  col_cluster_tree = TRUE,
  show_rownames = FALSE,
  show_colnames = NULL,
  annotation_col = NULL,
  annotation_palette = NULL,
  raster = NULL,
  na_col = "#C2C9CF",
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

- plot_width, plot_height:

  Export dimensions in inches. Omitted dimensions start at 7 inches and
  expand to fit the matrix, labels and legends.

- scale:

  Standardize rows (`"row"`, the default), columns (`"column"`), or
  neither (`"none"`). Applied after and independently of
  `log_transform`.

- cluster_rows, cluster_cols:

  Whether to cluster rows or columns, or compatible `hclust` objects.
  Clustering controls the heatmap order.

- row_cluster_tree, col_cluster_tree:

  Whether to display the row or column clustering tree. Both default to
  `TRUE`. Hiding a tree preserves clustering order. No tree is drawn
  when clustering for that axis is disabled or cannot be computed.

- show_rownames:

  Whether to display row labels. Defaults to `FALSE`.

- show_colnames:

  Whether to display column labels. `NULL` displays them automatically
  for at most 40 samples.

- annotation_col:

  Optional column in `colData(x)` for a categorical sample strip. The
  strip follows the filtered and clustered sample order.

- annotation_palette:

  Optional colours for the sample strip. Name the colours by group to
  use the same assignments across figures.

- raster:

  Draw cells as a raster. `NULL` uses a raster above 10,000 cells. Set
  to `FALSE` for vector tiles at any size. Text and trees remain vector
  elements on vector devices.

- na_col:

  Color for missing values.

- log_transform:

  `NULL` (default) uses recorded abundance scale metadata: raw values
  are transformed with `log2(x + 1e-6)`, while already logged values are
  unchanged. `FALSE` always uses the supplied values unchanged. `TRUE`
  requests the same transformation for raw values, but warns and is
  ignored for already logged values. This argument must be named after
  `...`.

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

[`glyvis::plot_heatmap()`](https://glycoverse.github.io/glyvis/reference/plot_heatmap.html)

## Examples

``` r
step_heatmap(cluster_cols = FALSE, show_rownames = TRUE)
#> <step "step_heatmap(cluster_cols = FALSE, show_rownames = TRUE)"> Heatmap
step_heatmap(annotation_col = "group", raster = FALSE)
#> <step "step_heatmap(annotation_col = \"group\", raster = FALSE)"> Heatmap
```
