# Step: N-glycan profile

Summarize annotated structures in an experiment with
`glycan_type = "N"`. Glycoproteomic inputs also require protein and site
annotations.

## Usage

``` r
step_plot_n_glycan_profile(
  .upstream = NULL,
  ...,
  weight = "equal",
  plot_width = NULL,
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
  distinct glycan structures in glycomics, or distinct combinations of
  `protein`, `protein_site`, and glycan structure in glycoproteomics.
  Abundance weighting uses
  [`glydet::wsum()`](https://glycoverse.github.io/glydet/reference/wsum.html)
  to sum the original linear-scale abundances over all rows and samples.
  Duplicate measurements contribute their summed abundance. Missing
  abundances are omitted; negative or infinite values and recorded
  non-raw scales are rejected.

- plot_width:

  Export width in inches. By default (`NULL`), the pies use four inches
  and the branch motif plot widens as needed.

- plot_height:

  Export height in inches.

- title:

  Optional plot title. Defaults to `NULL`.

- width, height:

  Plot-area dimensions in millimetres. With `NULL`, both dimensions
  default to 50 mm, except that the branch bar plot widens to fit its
  x-axis labels. Use `NA` to fill the available device dimension.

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

This terminal step stores four plots, each prefixed by its node ID:

- `n_glycan_type`: proportions of oligomannose, hybrid and complex
  glycans.

- `n_glycan_core`: core fucosylation and bisecting GlcNAc.

- `n_glycan_antennae`: distribution of antenna counts.

- `n_glycan_branch_motifs`: branch motif frequencies. A glycan can
  contribute to several motif bars.

Abundance weighting requires raw, linear-scale abundances.

## See also

[`glyvis::plot_n_core_pie()`](https://glycoverse.github.io/glyvis/reference/plot_n_core_pie.html),
[`glyvis::plot_n_branch_pie()`](https://glycoverse.github.io/glyvis/reference/plot_n_core_pie.html),
[`glyvis::plot_n_branch_bar()`](https://glycoverse.github.io/glyvis/reference/plot_n_core_pie.html),
[`glyvis::plot_n_type_pie()`](https://glycoverse.github.io/glyvis/reference/plot_n_core_pie.html).

## Examples

``` r
blueprint(step_plot_n_glycan_profile())
#> Blueprint (root accepts exp)
#> └─ node_1  step_plot_n_glycan_profile() (terminal)
```
