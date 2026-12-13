# Step: Draw Glycan Structures

Draw SNFG cartoon grids for all unique non-missing glycan structures in
an experiment using
[`glydraw::draw_cartoons()`](https://glycoverse.github.io/glydraw/reference/draw_cartoons.html).

## Usage

``` r
step_draw_glycans(
  .upstream = NULL,
  ...,
  max_n = 36L,
  nrow = NULL,
  ncol = NULL,
  plot_width = NULL,
  plot_height = NULL,
  show_linkage = TRUE,
  orient = "left",
  highlight = NULL,
  style = glydraw::style_glydraw(),
  red_end = NULL,
  layout = NULL,
  auto_size = TRUE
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

- show_linkage:

  Show glycosidic linkage annotations or not. Default is TRUE.
  Substituent annotations are always shown.

- orient:

  Direction in which the glycan extends from its reducing end: one of
  `"left"`, `"right"`, `"up"`, or `"down"`. Defaults to `"left"`.

- highlight:

  An integer vector specifying the node indices to highlight. This
  argument is applicable only when `structure` is a
  [`glyrepr::glycan_structure()`](https://glycoverse.github.io/glyrepr/reference/glycan_structure.html).
  Note that for a
  [`glyrepr::glycan_structure()`](https://glycoverse.github.io/glyrepr/reference/glycan_structure.html),
  the node indices correspond exactly to the monosaccharides in its
  printed IUPAC nomenclature. For example, given
  `glyrepr::as_glycan_structure("Gal(b1-3)[GlcNAc(b1-6)]GalNAc(a1-")`,
  setting `highlight = c(1, 3)` will highlight the "Gal" and "GalNAc"
  nodes.

- style:

  A
  [`style_glydraw()`](https://glycoverse.github.io/glydraw/reference/style_glydraw.html)
  object that controls the cartoon's visual appearance.

- red_end:

  Reducing-end annotation. `NULL`, the default, uses `red_end` from
  `style`. A non-`NULL` value overrides `style$red_end`. Ignored when
  `style$red_end_length` is `0` or the glycan is an alditol. To annotate
  an amino-acid sequence, tag its single glycosite as, for example,
  `"ABC<site>D</site>EFG"`.

- layout:

  Optional layout override, `"SNFG"` or `"linear"`. By default preserve
  the selected `style`.

- auto_size:

  When only one export dimension is set, calculate the other from the
  native cartoon aspect ratio. With neither dimension set, `TRUE` uses
  native sizing and `FALSE` uses the global export dimensions.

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
