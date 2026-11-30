# Log-transform abundances

Apply
[`glyclean::transform_log()`](https://glycoverse.github.io/glyclean/reference/transform_log.html)
to the active experiment. Glyclean converts from the stored abundance
scale and records the new scale. For log-ratio coordinates use
[`step_coda()`](https://glycoverse.github.io/glysmith/dev/reference/step_coda.md).

## Usage

``` r
step_transform_log(.upstream = NULL, ..., base = 2)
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

- base:

  Logarithm base: `2` (default), `exp(1)` for natural logarithms, or
  `10`. These correspond to `"log2"`, `"log"`, and `"log10"` metadata.

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Examples

``` r
step_transform_log(base = 10)
#> <step "step_transform_log(base = 10)"> Log-transform abundances
```
