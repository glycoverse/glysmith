# Compose a tree of analytical steps

Use the native R pipe (`|>`) to pass a route as the first argument of
the next step, and name analysis options. Each top-level route starts on
the experiment supplied to
[`forge_analysis()`](https://glycoverse.github.io/glysmith/dev/reference/forge_analysis.md).
A branch starts on its producer's output. Comma-separated routes in
`blueprint()` run independently. Use
[`fork()`](https://glycoverse.github.io/glysmith/dev/reference/fork.md)
to share one producer among sibling routes and
[`br()`](https://glycoverse.github.io/glysmith/dev/reference/br.md) to
continue the main route after a side analysis. See
[`vignette("blueprint")`](https://glycoverse.github.io/glysmith/dev/articles/blueprint.md).

## Usage

``` r
blueprint(...)
```

## Arguments

- ...:

  One or more routes, optionally named. A trailing comma is allowed.

## Value

`blueprint()` returns a validated blueprint. Printing it draws each
analysis step beneath its producer and shows its result ID.

## Examples

``` r
blueprint(
  step_preprocess() |>
  step_dea_limma() |>
  fork(
    step_volcano(),
    step_filter_sig_vars() |> step_heatmap()
  )
)
#> Blueprint (root accepts exp)
#> └─ node_1  step_preprocess() (exp)
#>   └─ node_2  step_dea_limma() (contrast)
#>     ├─ node_3  step_volcano() (terminal)
#>     └─ node_4  step_filter_sig_vars() (filtered_exp)
#>       └─ node_5  step_heatmap() (terminal)
blueprint(
  scores = step_pca(),
  differential = step_dea_limma()
)
#> Blueprint (root accepts exp)
#> ├─ node_1  step_pca() [scores] (terminal)
#> └─ node_2  step_dea_limma() [differential] (contrast)
```
