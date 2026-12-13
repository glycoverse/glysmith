# Retain features called by SAM or EBAM

With one fitted threshold, use the backend calls. With several
thresholds, select one from the fitted grid. EBAM calls use its
inclusive score tails. Returns an experiment in the original row order.

## Usage

``` r
step_filter_calls(.upstream = NULL, ..., threshold = NULL, q_cutoff = NULL)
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

- threshold:

  A fitted SAM delta or EBAM posterior threshold.

- q_cutoff:

  For SAM only, select by maximum feature q-value instead of using a
  delta. Cannot be combined with `threshold`.

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Examples

``` r
blueprint(step_dea_sam(delta = c(0.5, 1)) |> step_filter_calls(threshold = 1))
#> Blueprint (root accepts exp)
#> └─ node_1  step_dea_sam(delta = c(0.5, 1)) (sam)
#>   └─ node_2  step_filter_calls(threshold = 1) (exp)
```
