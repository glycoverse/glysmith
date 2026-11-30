# Step: t-SNE

Perform t-SNE analysis using
[`glystats::gly_tsne()`](https://glycoverse.github.io/glystats/reference/gly_tsne.html)
and plot a t-SNE plot using
[`glyvis::plot_tsne()`](https://glycoverse.github.io/glyvis/reference/plot_tsne.html).
Note that the result of t-SNE largely depends on the `perplexity`
parameter. Usually it's a trial-and-error process to find the best value
iteratively. If you are not satisfied with the result, manually call
[`glyvis::plot_tsne()`](https://glycoverse.github.io/glyvis/reference/plot_tsne.html)
with different `perplexity` values to find the best one. The upstream
step supplies the experiment.

## Usage

``` r
step_tsne(
  .upstream = NULL,
  dims = 2,
  perplexity = 30,
  plot_width = 5,
  plot_height = 5,
  ...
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

- dims:

  Number of output dimensions. Default is 2.

- perplexity:

  Perplexity parameter for t-SNE. Default is 30.

- plot_width:

  Width of the plot in inches. Default is 5.

- plot_height:

  Height of the plot in inches. Default is 5.

- ...:

  Additional arguments passed to
  [`Rtsne::Rtsne()`](https://rdrr.io/pkg/Rtsne/man/Rtsne.html).

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## See also

[`glystats::gly_tsne()`](https://glycoverse.github.io/glystats/reference/gly_tsne.html),
[`glyvis::plot_tsne()`](https://glycoverse.github.io/glyvis/reference/plot_tsne.html)

## Examples

``` r
step_tsne()
#> <step "step_tsne()"> t-SNE
step_tsne(perplexity = 30)
#> <step "step_tsne(perplexity = 30)"> t-SNE
```
