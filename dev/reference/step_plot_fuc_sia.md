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

- plot_width, plot_height:

  Export width and height in inches.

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

This terminal step stores one plot in the result under
`<node>__fuc_sia`. Abundance weighting requires raw, linear-scale
abundances.

## See also

[`glyvis::plot_fuc_sia_pie()`](https://glycoverse.github.io/glyvis/reference/plot_fuc_sia_pie.html)

## Examples

``` r
bp <- blueprint(step_plot_fuc_sia())
if (rlang::is_installed(c("glyvis (>= 0.9.0)", "glyrepr (>= 1.2.0)"))) {
  result <- forge_analysis(glyexp::real_experiment2, bp)
  cast_plot(result, "node_1__fuc_sia")
}
```
