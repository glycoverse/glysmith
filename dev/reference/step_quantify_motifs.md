# Step: Quantify Motifs

Quantify a custom set of glycan motifs using
[`glydet::quantify_motifs()`](https://glycoverse.github.io/glydet/reference/quantify_motifs.html).
Supports known motif names from the GlycoMotif database, glycan
structure strings (optionally named), `glyrepr_structure` vectors, or
motif specifications from `glymotif`. Works with any glycan type.

This step requires `exp` (experiment data).

## Usage

``` r
step_quantify_motifs(
  .upstream = NULL,
  ...,
  motifs = NULL,
  method = "relative",
  alignments = NULL,
  ignore_linkages = FALSE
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

- motifs:

  Custom motif set passed to
  [`glydet::quantify_motifs()`](https://glycoverse.github.io/glydet/reference/quantify_motifs.html).
  Can be a character vector of known motif names or glycan structure
  strings (optionally named), a `glyrepr_structure` object, or a motif
  specification from
  [`glymotif::dynamic_motifs()`](https://glycoverse.github.io/glymotif/reference/dynamic_motifs.html),
  [`glymotif::branch_motifs()`](https://glycoverse.github.io/glymotif/reference/branch_motifs.html),
  or
  [`glymotif::db_motifs()`](https://glycoverse.github.io/glymotif/reference/db_motifs.html).
  If `NULL`, this step will be skipped.

- method:

  Method for motif quantification (`"relative"` or `"absolute"`).
  Default is `"relative"`.

- alignments:

  Optional character vector specifying the alignment method for each
  motif. Values can be `"terminal"`, `"substructure"`, `"core"`,
  `"whole"`, or `"exact"`. Default is `NULL`, which uses
  `"substructure"` (or the database motif alignments when applicable).

- ignore_linkages:

  Logical; if `TRUE`, glycosidic linkages are ignored when matching
  motifs. Default is `FALSE`.

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Details

Data required:

- `exp`: The experiment to quantify motifs for

Data generated:

- `motif_exp`: The experiment with quantified motifs

Tables generated:

- `motifs`: A table containing the quantified motifs.

## See also

[`glydet::quantify_motifs()`](https://glycoverse.github.io/glydet/reference/quantify_motifs.html),
[`glymotif::have_motifs()`](https://glycoverse.github.io/glymotif/reference/have_motif.html)

## Examples

``` r
step_quantify_motifs(
  motifs = c(
    Lx = "Hex(??-?)[dHex(??-?)]HexNAc(??-",
    sLx = "NeuAc(??-?)Hex(??-?)[dHex(??-?)]HexNAc(??-"
  )
)
#> <step "step_quantify_motifs(motifs = c(Lx =
#> \"Hex(??-?)[dHex(??-?)]HexNAc(??-\", sLx =
#> \"NeuAc(??-?)Hex(??-?)[dHex(??-?)]HexNAc(??-\"))"> Motif quantification
step_quantify_motifs(motifs = c("Lewis x", "Sialyl Lewis x"))
#> <step "step_quantify_motifs(motifs = c(\"Lewis x\", \"Sialyl Lewis x\"))">
#> Motif quantification
```
