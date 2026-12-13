# Add GlyTouCan accessions from a local structure lookup

Use
[`glydb::struc_to_glytoucan()`](https://glycoverse.github.io/glydb/reference/struc_to_glytoucan.html)
on non-missing structures. Unmatched entries retain missing accessions
and all abundance rows are preserved.

## Usage

``` r
step_annotate_glytoucan(
  .upstream = NULL,
  ...,
  column = "glytoucan",
  overwrite = FALSE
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

- column:

  Name of the new rowData column.

- overwrite:

  Replace an existing accession column.

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Examples

``` r
blueprint(step_annotate_glytoucan())
#> Blueprint (root accepts exp)
#> └─ node_1  step_annotate_glytoucan() (exp)
```
