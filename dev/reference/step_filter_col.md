# Filter experiment samples by column annotations

Keep samples (assay columns) whose annotations satisfy a condition. All
variables are retained. Inspect
`names(SummarizedExperiment::colData(exp))` for annotation names. Use
`.sample` to match the IDs in `colnames(exp)`.

## Usage

``` r
step_filter_col(.upstream = NULL, ..., .drop_levels = FALSE)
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

[`step_filter_row()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_row.md),
[`glyexp::filter_col()`](https://glycoverse.github.io/glyexp/reference/filter_col.html)

## Examples

``` r
exp <- glyexp::real_experiment2
table(exp$group)
#> 
#>  H  M  Y  C 
#> 26 36 35 47 
# Start a route with samples from either H or C.
bp <- blueprint(step_filter_col(NULL, group %in% c("H", "C"), .drop_levels = TRUE))
selected <- cast_exp(forge_analysis(exp, bp))
table(selected$group)
#> 
#>  H  C 
#> 26 47 

# After a row filter, the pipe supplies the first argument.
blueprint(
  step_filter_row(NULL, !is.na(glycan_structure)) |>
    step_filter_col(group == "H")
)
#> Blueprint (root accepts exp)
#> └─ node_1  step_filter_row(NULL, !is.na(glycan_structure)) (exp)
#>   └─ node_2  step_filter_col(group == "H") (exp)
```
