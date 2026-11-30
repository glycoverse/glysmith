# Step: Plot the glycosite profile

Plot two count distributions for the current glycoproteomics experiment
(`exp`), pooling annotations across samples. Glycomics inputs skip this
step.

## Usage

``` r
step_plot_glycosite_profile(
  .upstream = NULL,
  ...,
  glycan_col = NULL,
  plot_width = 4,
  plot_height = 4,
  weight = "equal",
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

- glycan_col:

  Row-annotation column identifying glycans. With `NULL` (default),
  complete `glycan_structure` annotations are used. If structures are
  absent or incomplete, a message is printed and `glycan_composition` is
  used for the whole experiment, so structure and composition
  identifiers are never mixed. Supply a column name to select it
  explicitly.

- plot_width, plot_height:

  Export width and height of each plot in inches.

- weight:

  Either `"equal"` (default), counting sites or proteins in each bin, or
  `"abundance"`, summing their glycoform abundances over all rows and
  samples with
  [`glydet::wsum()`](https://glycoverse.github.io/glydet/reference/wsum.html).
  Abundance weighting requires non-negative, finite, linear-scale
  abundances; missing values are omitted. These sums describe measured
  glycoforms, not independently measured protein abundance.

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

- `glycans_per_site` counts sites by the number of distinct glycans
  observed at each protein and site position, using
  [`glyvis::plot_glycans_per_site()`](https://glycoverse.github.io/glyvis/reference/plot_glycans_per_site.html).

- `sites_per_protein` counts proteins by the number of distinct
  glycosylation sites observed on each protein, using
  [`glyvis::plot_sites_per_protein()`](https://glycoverse.github.io/glyvis/reference/plot_glycans_per_site.html).

## Examples

``` r
bp <- blueprint(step_plot_glycosite_profile())
if (requireNamespace("glyvis", quietly = TRUE)) {
  result <- forge_analysis(glyexp::real_experiment, bp)
  cast_plot(result, "node_1__glycans_per_site")
  cast_plot(result, "node_1__sites_per_protein")
}
```
