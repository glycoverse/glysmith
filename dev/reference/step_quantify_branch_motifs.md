# Step: Quantify Branch Motifs

Quantify N-glycan branch motifs using
[`glydet::quantify_motifs()`](https://glycoverse.github.io/glydet/reference/quantify_motifs.html)
with
[`glymotif::branch_motifs()`](https://glycoverse.github.io/glymotif/reference/branch_motifs.html).
This extracts specific N-glycan branching patterns (bi-antennary,
tri-antennary, etc.). Only works with N-glycans.

This step requires `exp` (experiment data).

## Usage

``` r
step_quantify_branch_motifs(.upstream = NULL, ..., method = "relative")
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

- method:

  Method for motif quantification ("relative" or "absolute"). Default is
  "relative".

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Details

Data required:

- `exp`: The experiment to quantify motifs for (must be N-glycans)

Data generated:

- `branch_motif_exp`: The experiment with quantified branch motifs

Tables generated:

- `branch_motifs`: A table containing the quantified branch motifs.

## See also

[`glydet::quantify_motifs()`](https://glycoverse.github.io/glydet/reference/quantify_motifs.html),
[`glymotif::branch_motifs()`](https://glycoverse.github.io/glymotif/reference/branch_motifs.html)

## Examples

``` r
step_quantify_branch_motifs()
#> <step "step_quantify_branch_motifs()"> Branch motif quantification
```
