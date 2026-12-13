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
  layout = "auto",
  digits = 1L,
  label = TRUE,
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

- layout:

  Pie labels can surround the sectors (`"radial"`) or form an aligned
  key (`"key"`). `"auto"` uses the key for more than four categories, a
  single category, or any share below 4%. Automatic dimensions account
  for the size of both text and cartoons.

- digits:

  Number of decimal places in pie percentages (0 to 6). Small positive
  shares are distinguished from zero.

- label:

  Show values above branch motif bars. The three pies use `layout` and
  `digits` for their annotations.

- plot_width:

  Export width in inches. By default (`NULL`), the pies use four inches
  and the branch motif plot widens as needed.

- plot_height:

  Export height in inches.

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
blueprint(step_plot_n_glycan_profile(layout = "key", digits = 0L, label = FALSE))
#> Blueprint (root accepts exp)
#> └─ node_1  step_plot_n_glycan_profile(layout = "key", digits = 0L, label = FALSE) (terminal)
```
