# Step: Draw Glycan Structures

Draw SNFG cartoon grids for all unique non-missing glycan structures in
an experiment using
[`glydraw::draw_cartoons()`](https://glycoverse.github.io/glydraw/reference/draw_cartoons.html).

## Usage

``` r
step_draw_glycans(
  .upstream = NULL,
  max_n = 36L,
  nrow = NULL,
  ncol = NULL,
  plot_width = NULL,
  plot_height = NULL,
  ...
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

- max_n:

  Maximum number of glycan structures drawn per plot page. Must be a
  positive integer. Default is `36L`.

- nrow, ncol:

  Positive integer numbers of rows and columns passed to
  [`glydraw::draw_cartoons()`](https://glycoverse.github.io/glydraw/reference/draw_cartoons.html).
  When both are supplied and `nrow * ncol < max_n`, each page holds at
  most `nrow * ncol` structures.

- plot_width, plot_height:

  Optional export width and height in inches. Default `NULL` preserves
  the native cartoon grid aspect ratio when saving via
  [`quench_result()`](https://glycoverse.github.io/glysmith/dev/reference/quench_result.md).

- ...:

  Additional arguments passed to
  [`glydraw::draw_cartoons()`](https://glycoverse.github.io/glydraw/reference/draw_cartoons.html),
  such as `show_linkage`, `orient`, `highlight`, `style`, or `red_end`.

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Details

Unique non-missing values are extracted from the `glycan_structure`
column of variable metadata in first-seen order. If there are no
`glycan_structure` values or all values are `NA`, this step is skipped.

When the number of unique structures exceeds `max_n` (or `nrow * ncol`
when both `nrow` and `ncol` are provided), structures are paginated
across multiple plots:

- Single page: stored as plot `glycans`.

- Multiple pages: stored as plots `glycans_1`, `glycans_2`, ...

## See also

[`glydraw::draw_cartoons()`](https://glycoverse.github.io/glydraw/reference/draw_cartoons.html)

## Examples

``` r
step_draw_glycans()
#> <step "step_draw_glycans()"> Draw glycan structures
bp <- blueprint(step_draw_glycans())
if (rlang::is_installed("glydraw", version = "0.10.0")) {
  result <- forge_analysis(glyexp::real_experiment2[1:4, ], bp)
  cast_plot(result, "node_1__glycans")
}
```
