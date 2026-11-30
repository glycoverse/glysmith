# Step: Quantify Dynamic Motifs

Quantify glycan motifs using
[`glydet::quantify_motifs()`](https://glycoverse.github.io/glydet/reference/quantify_motifs.html)
with
[`glymotif::dynamic_motifs()`](https://glycoverse.github.io/glymotif/reference/dynamic_motifs.html).
This extracts all possible motifs from glycan structures. Works with any
glycan type.

This step requires `exp` (experiment data).

## Usage

``` r
step_quantify_dynamic_motifs(
  .upstream = NULL,
  ...,
  max_size = 3,
  method = "relative"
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

- max_size:

  Maximum size of motifs to extract. Default is 3.

- method:

  Method for motif quantification ("relative" or "absolute"). Default is
  "relative".

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Details

Data required:

- `exp`: The experiment to quantify motifs for

Data generated:

- `dynamic_motif_exp`: The experiment with quantified motifs

Tables generated:

- `dynamic_motifs`: A table containing the quantified motifs.

## See also

[`glydet::quantify_motifs()`](https://glycoverse.github.io/glydet/reference/quantify_motifs.html),
[`glymotif::dynamic_motifs()`](https://glycoverse.github.io/glymotif/reference/dynamic_motifs.html)

## Examples

``` r
step_quantify_dynamic_motifs()
#> <step "step_quantify_dynamic_motifs()"> Dynamic motif quantification
```
