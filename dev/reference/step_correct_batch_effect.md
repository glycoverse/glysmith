# Correct batch effects

Apply
[`glyclean::auto_correct_batch_effect()`](https://glycoverse.github.io/glyclean/reference/auto_correct_batch_effect.html)
to correct batches when the proportion of affected features exceeds its
threshold. Select ComBat or limma to apply
[`glyclean::correct_batch_effect()`](https://glycoverse.github.io/glyclean/reference/correct_batch_effect.html)
directly.

## Usage

``` r
step_correct_batch_effect(
  .upstream = NULL,
  ...,
  method = c("auto", "combat", "limma"),
  group_col = "group",
  batch_col = "batch",
  prop_threshold = 0.3,
  check_confounding = TRUE,
  confounding_threshold = 0.4,
  batch = "batch",
  group = NULL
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

- method:

  Batch correction method, one of `"auto"`, `"combat"` or `"limma"`.

- group_col, batch_col:

  Group and batch columns for automatic correction.

- prop_threshold:

  Proportion of batch-associated features required for automatic
  correction.

- check_confounding, confounding_threshold:

  Whether to test for batch/group confounding and the threshold used by
  that test.

- batch, group:

  Batch and group assignments for ComBat or limma.

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Examples

``` r
step_correct_batch_effect(method = "auto", batch_col = "plate", prop_threshold = 0.2)
#> <step "step_correct_batch_effect(method = \"auto\", batch_col = \"plate\",
#> prop_threshold = 0.2)"> Correct batch effects (auto)
step_correct_batch_effect(method = "limma", batch = "plate", group = "group")
#> <step "step_correct_batch_effect(method = \"limma\", batch = \"plate\", group =
#> \"group\")"> Correct batch effects (limma)
```
