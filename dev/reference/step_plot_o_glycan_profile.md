# Step: O-GalNAc core profile

Summarize O-GalNAc structures in an experiment with `glycan_type` set to
`"O"` or `"O-GalNAc"`. Other O-glycan types are not supported.
Proportions use the structures matching the selected cores.
Glycoproteomic inputs also require protein and site annotations.

## Usage

``` r
step_plot_o_glycan_profile(
  .upstream = NULL,
  ...,
  core_set = "4cores",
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

- core_set:

  Either `"4cores"` (default), showing Core 1-4, or `"8cores"`, showing
  Core 1-8.

- weight:

  Either `"equal"` (default) or `"abundance"`. Equal weighting counts
  distinct glycan structures in glycomics, or distinct combinations of
  `protein`, `protein_site`, and glycan structure in glycoproteomics.
  Abundance weighting uses
  [`glydet::wsum()`](https://glycoverse.github.io/glydet/reference/wsum.html)
  to sum the original linear-scale abundances over all rows and samples.
  Duplicate measurements contribute their summed abundance. Missing
  abundances are omitted; negative or infinite values and recorded
  non-raw scales are rejected.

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
`<node>__o_glycan_profile`. Abundance weighting requires raw,
linear-scale abundances.

## See also

[`glyvis::plot_o_type_pie()`](https://glycoverse.github.io/glyvis/reference/plot_o_type_pie.html)

## Examples

``` r
blueprint(step_plot_o_glycan_profile(core_set = "8cores"))
#> Blueprint (root accepts exp)
#> └─ node_1  step_plot_o_glycan_profile(core_set = "8cores") (terminal)
```
