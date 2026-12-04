# Filter experiment variables by row annotations

Keep variables (assay rows) whose annotations satisfy a condition. All
samples are retained. Inspect
`names(SummarizedExperiment::rowData(exp))` for annotation names. Use
`.variable` to match the IDs in `rownames(exp)`.

## Usage

``` r
step_filter_row(.upstream = NULL, ..., .drop_levels = FALSE)
```

## Arguments

- .upstream:

  The preceding blueprint step. When this filter starts a route or a
  branch, write `NULL` before the first condition. After `|>`, start
  with the condition because the pipe supplies the preceding step.
  Supply the experiment to
  [`forge_analysis()`](https://glycoverse.github.io/glysmith/dev/reference/forge_analysis.md)
  when running the blueprint.

- ...:

  Logical conditions evaluated on the incoming annotations when the
  blueprint runs. Write column names without quotes and quote text
  values. Use `==` for one value, `%in%` for any of several values, and
  `!is.na(column)` to keep nonmissing values. Comma-separated conditions
  must all be true. A result of `FALSE` or `NA` drops that entry.

- .drop_levels:

  By default (`FALSE`), factor annotations keep their levels. Set to
  `TRUE` to drop unused levels of factors referenced in the conditions.
  The remaining levels keep their original order.

## Value

A `glysmith_step` or a route connected to its upstream. When run, the
step passes the filtered experiment to the next step and saves the
incoming experiment as the node's `full_exp` output.

## See also

[`step_filter_col()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_col.md),
[`glyexp::filter_row()`](https://glycoverse.github.io/glyexp/reference/filter_col.html)

## Examples

``` r
exp <- glyexp::real_experiment2
ids <- head(rownames(exp), 5)
# Among those five IDs, keep variables with a recorded structure.
bp <- blueprint(step_filter_row(NULL, .variable %in% ids, !is.na(glycan_structure)))
selected <- cast_exp(forge_analysis(exp, bp))
rownames(selected)
#> [1] "Hex(3)HexNAc(3)"         "Hex(3)HexNAc(7)"        
#> [3] "Hex(5)HexNAc(2)"         "Hex(6)HexNAc(4)NeuAc(2)"
#> [5] "Hex(4)HexNAc(3)"        
```
