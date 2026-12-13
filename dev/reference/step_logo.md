# Step: Logo Plot

Create a logo plot for glycosylation sites using
[`glyvis::plot_logo()`](https://glycoverse.github.io/glyvis/reference/plot_logo.html).
The logo plot visualizes the amino acid sequence patterns around
glycosylation sites. This step is only applicable for glycoproteomics
experiments. The upstream step supplies the experiment.

## Usage

``` r
step_logo(
  .upstream = NULL,
  ...,
  n_aa = 5L,
  fasta = NULL,
  plot_width = 5,
  plot_height = 3,
  tax_id = 9606L,
  logo_args = list(),
  show_legend = TRUE,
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

- n_aa:

  The number of amino acids to the left and right of the glycosylation
  site. For example, if `n_aa = 5`, the resulting sequence will contain
  11 amino acids.

- fasta:

  The path to the FASTA file containing protein sequences. If
  [`glyclean::add_site_seq()`](https://glycoverse.github.io/glyclean/reference/add_site_seq.html)
  has been called on the experiment, this argument can be omitted. When
  `site_sequence` is missing and `fasta` is `NULL`, UniProt.ws is used
  to fetch protein sequences automatically.

- plot_width:

  Width of the plot in inches. Default is 5.

- plot_height:

  Height of the plot in inches. Default is 3.

- tax_id:

  The NCBI taxonomy ID used for UniProt.ws lookups. Defaults to 9606.

- logo_args:

  Named list of glyph options passed to
  [`ggseqlogo::geom_logo()`](https://rdrr.io/pkg/ggseqlogo/man/geom_logo.html),
  for example `list(method = "prob")`. An explicit
  `logo_args$col_scheme` takes precedence over `palette`.

- show_legend:

  Show the residue colour key. By default, ggseqlogo's amino acid groups
  (Acidic, Basic, Hydrophobic, Neutral and Polar) use stable colours
  across panels.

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

[`glyvis::plot_logo()`](https://glycoverse.github.io/glyvis/reference/plot_logo.html)

## Examples

``` r
step_logo()
#> <step "step_logo()"> Logo plot
step_logo(fasta = "proteins.fasta")
#> <step "step_logo(fasta = \"proteins.fasta\")"> Logo plot
```
