# Filter rows by a structural glycan pattern

Keep rows whose structures match the supplied
[`glyrex::rex_detect()`](https://glycoverse.github.io/glyrex/reference/rex_detect.html)
expression. Unannotated structures are excluded in either direction
unless `keep_missing` is true. The `structure_filter` table records all
decisions.

## Usage

``` r
step_filter_structure(
  .upstream = NULL,
  ...,
  pattern = NULL,
  negate = FALSE,
  keep_missing = FALSE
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

- pattern:

  One glyrex expression or a compiled pattern.

- negate:

  Keep non-matching structures.

- keep_missing:

  Also keep rows without a structure.

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Examples

``` r
blueprint(step_filter_structure(pattern = "Fuc") |> step_pca())
#> Blueprint (root accepts exp)
#> └─ node_1  step_filter_structure(pattern = "Fuc") (exp)
#>   └─ node_2  step_pca() (terminal)
```
