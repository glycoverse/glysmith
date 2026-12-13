# Test for batch effects in each feature

Run
[`glyclean::detect_batch_effect()`](https://glycoverse.github.io/glyclean/reference/detect_batch_effect.html)
on the active experiment and save the feature identifiers (`.variable`)
and ANOVA p-values (`p_value`) in the `batch_effect` result table.

## Usage

``` r
step_detect_batch_effect(.upstream = NULL, ..., batch = "batch", group = NULL)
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

- batch:

  Either a factor/character vector specifying batch assignments for each
  sample, or a string specifying the column name in
  [`colData()`](https://rdrr.io/pkg/SummarizedExperiment/man/SummarizedExperiment-class.html).
  Defaults to "batch".

- group:

  Either a factor/character vector specifying group assignments for each
  sample, or a string specifying the column name in
  [`colData()`](https://rdrr.io/pkg/SummarizedExperiment/man/SummarizedExperiment-class.html).
  If provided, it will be used as a covariate in the ANOVA model. This
  is useful when you have an unbalanced design. Default to NULL.

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Examples

``` r
step_detect_batch_effect(batch = "plate", group = "group")
#> <step "step_detect_batch_effect(batch = \"plate\", group = \"group\")"> Detect
#> batch effects
```
