# Step: Subset Groups

Subset the experiment to specific groups using the `group` column in
sample information. This is useful when downstream steps require exactly
two groups for comparison. Usually run after
[`step_preprocess()`](https://glycoverse.github.io/glysmith/dev/reference/step_preprocess.md)
and before DEA or enrichment steps.

This step requires `exp` (experiment data).

## Usage

``` r
step_subset_groups(.upstream = NULL, ..., groups = NULL)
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

- groups:

  Group names to keep. If `NULL`, this step will be skipped.

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Details

Data required:

- `exp`: The experiment to subset

Data generated:

- `full_exp`: The original experiment before subsetting

This step overwrites `exp` in the context with the subset experiment.

## Examples

``` r
step_subset_groups(groups = c("H", "C"))
#> <step "step_subset_groups(groups = c(\"H\", \"C\"))"> Subset groups
```
