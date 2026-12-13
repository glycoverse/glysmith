# Add structural properties to variable annotations

Retain the original abundance matrix and append structural properties to
rowData. Select any of these properties with
[`step_filter_row()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_row.md).

## Usage

``` r
step_add_meta_properties(
  .upstream = NULL,
  ...,
  mp_fns = NULL,
  struc_col = "glycan_structure",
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

- mp_fns:

  Named list of property functions, or names from
  [`glydet::all_mp_fns()`](https://glycoverse.github.io/glydet/reference/all_mp_fns.html)
  such as `c("nFc", "nS")`. By default use all.

- struc_col:

  The column name of the glycan structures in the variable information
  tibble. Default is "glycan_structure".

- overwrite:

  Whether to overwrite the existing meta-property columns. Default is
  FALSE, raising an error if the existing columns are found.

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Examples

``` r
blueprint(step_add_meta_properties(mp_fns = c("nFc", "nS")) |>
  step_filter_row(nFc > 0))
#> Blueprint (root accepts exp)
#> └─ node_1  step_add_meta_properties(mp_fns = c("nFc", "nS")) (exp)
#>   └─ node_2  step_filter_row(nFc > 0) (exp)
```
