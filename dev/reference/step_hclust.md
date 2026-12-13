# Cluster abundance profiles hierarchically

Export merge heights, dendrogram coordinates and assignments for each
requested cut. Use `k` in
[`step_filter_cluster()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_cluster.md)
to select a cut.

## Usage

``` r
step_hclust(
  .upstream = NULL,
  ...,
  on = "variable",
  k_values = c(2, 3, 4, 5),
  scale = TRUE,
  add_info = TRUE,
  log_transform = NULL,
  dist.method = "euclidean",
  hclust.method = "complete",
  p = 2,
  plot_width = 8,
  plot_height = 5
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

- on:

  A character string specifying what to cluster. Either "variable"
  (default) to cluster variables/features, or "sample" to cluster
  samples/observations.

- k_values:

  A numeric vector specifying the number of clusters to cut the tree
  into. Default is c(2, 3, 4, 5). If NULL, no cluster assignments are
  returned.

- scale:

  A logical indicating whether to scale the data before clustering.
  Default is TRUE.

- add_info:

  A logical value. If TRUE (default), sample information from the
  experiment will be added to the result tibbles. If FALSE, only the
  clustering results are returned.

- log_transform:

  `NULL` (default) uses `metadata(exp)$scale` to avoid logging data
  twice. `TRUE` requests the method's log transformation for raw data;
  if the input is already on `"log"`, `"log2"`, `"log10"`, or `"logx"`,
  it warns and uses the supplied values unchanged. `FALSE` always uses
  the supplied values unchanged. This argument must be named when it
  follows `...`.

- dist.method:

  Distance metric for
  [`stats::dist()`](https://rdrr.io/r/stats/dist.html).

- hclust.method:

  Linkage method for
  [`stats::hclust()`](https://rdrr.io/r/stats/hclust.html).

- p:

  Power for Minkowski distance.

- plot_width, plot_height:

  Plot dimensions in inches.

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Examples

``` r
blueprint(step_hclust(on = "sample") |> step_filter_cluster(k = 3, clusters = 1:2))
#> Blueprint (root accepts exp)
#> └─ node_1  step_hclust(on = "sample") (cluster)
#>   └─ node_2  step_filter_cluster(clusters = 1:2, k = 3) (exp)
```
