# Cluster abundance profiles with k-means

Store feature or sample assignments in `kmeans` and plot cluster sizes.
Connect
[`step_filter_cluster()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_cluster.md)
to retain selected clusters.

## Usage

``` r
step_kmeans(
  .upstream = NULL,
  ...,
  on = "variable",
  centers = 3,
  scale = TRUE,
  add_info = TRUE,
  log_transform = NULL,
  iter.max = 10L,
  nstart = 1L,
  algorithm = "Hartigan-Wong",
  seed = 1L,
  plot_width = 6,
  plot_height = 4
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

- centers:

  Either the number of clusters (integer) or a set of initial cluster
  centers. Default is 3.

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

- iter.max:

  the maximum number of iterations allowed.

- nstart:

  if `centers` is a number, how many random sets should be chosen?

- algorithm:

  character: may be abbreviated. Note that `"Lloyd"` and `"Forgy"` are
  alternative names for one algorithm.

- seed:

  Nonnegative integer seed for reproducible initialization.

- plot_width, plot_height:

  Plot dimensions in inches.

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Examples

``` r
blueprint(step_kmeans(centers = 3, seed = 42) |> step_filter_cluster(clusters = 1))
#> Blueprint (root accepts exp)
#> └─ node_1  step_kmeans(centers = 3, seed = 42) (cluster)
#>   └─ node_2  step_filter_cluster(clusters = 1) (exp)
```
