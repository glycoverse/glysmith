# Step: Annotated structures per composition

Count distinct annotated structures within each composition across
samples, proteins and sites. Each eligible row needs both
`glycan_composition` and `glycan_structure`. When structures are
inferred, the counts describe candidate annotations and cannot establish
how many isomers were measured.

## Usage

``` r
step_plot_isomers_per_comp(
  .upstream = NULL,
  ...,
  weight = "equal",
  label = TRUE,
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

  Either `"equal"` (default), counting compositions in each bin, or
  `"abundance"`, summing their abundances across all eligible rows and
  samples using
  [`glydet::wsum()`](https://glycoverse.github.io/glydet/reference/wsum.html).
  Abundance weighting requires finite, non-negative, raw linear-scale
  abundances; missing values are omitted.

- label:

  Show the count or scaled pooled abundance above each bar. Count labels
  are exact. Abundance labels use the same units as the axis.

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
`<node>__isomers_per_comp`. Abundance weighting requires raw,
linear-scale abundances.

## See also

[`glyvis::plot_isomers_per_comp()`](https://glycoverse.github.io/glyvis/reference/plot_isomers_per_comp.html)

## Examples

``` r
blueprint(step_plot_isomers_per_comp())
#> Blueprint (root accepts exp)
#> └─ node_1  step_plot_isomers_per_comp() (terminal)
```
