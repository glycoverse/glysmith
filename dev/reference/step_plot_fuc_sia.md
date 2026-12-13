# Step: Fucosylation and sialylation

Pool glycan compositions across samples and plot the four combinations
of fucose (dHex) and sialic acid (NeuAc or NeuGc) presence.
Glycoproteomic inputs also require protein and site annotations.

## Usage

``` r
step_plot_fuc_sia(
  .upstream = NULL,
  ...,
  weight = "equal",
  layout = "auto",
  digits = 1L,
  plot_width = 4,
  plot_height = 4,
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

- weight:

  Either `"equal"` (default) or `"abundance"`. Equal weighting counts
  distinct compositions, or distinct combinations of `protein`,
  `protein_site`, and composition for glycoproteomics. Abundance
  weighting sums raw, linear-scale abundances across all rows and
  samples, including duplicate measurements. Missing abundances are
  omitted; negative and infinite values and recorded non-raw scales are
  rejected.

- layout:

  Pie labels can surround the sectors (`"radial"`) or form an aligned
  key (`"key"`). `"auto"` uses the key for more than four categories, a
  single category, or any share below 4%. Automatic dimensions account
  for the size of both text and cartoons.

- digits:

  Number of decimal places in pie percentages (0 to 6). Small positive
  shares are distinguished from zero.

- plot_width, plot_height:

  Export width and height in inches.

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

This terminal step stores one plot in the result under
`<node>__fuc_sia`. Abundance weighting requires raw, linear-scale
abundances.

## See also

[`glyvis::plot_fuc_sia_pie()`](https://glycoverse.github.io/glyvis/reference/plot_fuc_sia_pie.html)

## Examples

``` r
bp <- blueprint(step_plot_fuc_sia(layout = "key", digits = 2L))
if (rlang::is_installed(c("glyvis (>= 0.11.0)", "glyrepr (>= 1.2.0)"))) {
  result <- forge_analysis(glyexp::real_experiment2, bp)
  cast_plot(result, "node_1__fuc_sia")
}
```
