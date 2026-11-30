# Fan out from the current blueprint output

Each branch receives the output of the same upstream route. A fork ends
the main route. Use
[`br()`](https://glycoverse.github.io/glysmith/dev/reference/br.md) to
continue from the producer after a side route.

## Usage

``` r
fork(.upstream, ...)
```

## Arguments

- .upstream:

  The route supplying all branches. Use `NULL` to create a fork fragment
  to attach inside another branch. Supply independent top-level routes
  directly to
  [`blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/blueprint.md).

- ...:

  One or more steps, route fragments or reusable blueprints. Argument
  names label the corresponding branches.

## Value

A fork specification to use in a blueprint.

## Examples

``` r
summaries <- fork(NULL, scores = step_pca(), qc = step_plot_qc())
blueprint(step_preprocess() |> fork(summaries, step_dea_limma()))
#> Blueprint (root accepts exp)
#> └─ node_1  step_preprocess() (exp)
#>   ├─ node_2  step_pca() [scores] (terminal)
#>   ├─ node_3  step_plot_qc() [qc] (terminal)
#>   └─ node_4  step_dea_limma() (contrast)
```
