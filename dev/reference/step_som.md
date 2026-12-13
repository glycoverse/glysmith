# Map profiles to a self-organizing grid

Store assignments, distances and exclusions in `som`. The `som_units`
table and map show the number of profiles assigned to every grid unit.

## Usage

``` r
step_som(
  .upstream = NULL,
  ...,
  on = "variable",
  grid = NULL,
  topology = "rectangular",
  rlen = 100L,
  scale = TRUE,
  seed = 1L,
  add_info = TRUE,
  log_transform = NULL,
  plot_width = 6,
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

  Axis to map. `"variable"` maps each glycan or glycoform across the
  supplied samples. `"sample"` maps each sample across variables.

- grid:

  Grid dimensions as two positive integers, `c(xdim, ydim)`. By default,
  the map is square with side length `min(5, floor(sqrt(n_train)))`,
  where `n_train` counts usable profiles.

- topology:

  Arrangement of the grid units, either `"rectangular"` (default) or
  `"hexagonal"`.

- rlen:

  Number of training epochs. Each epoch makes as many online updates as
  there are training profiles.

- scale:

  Whether to center and standardize each input coordinate across the
  retained profiles, as in
  [`gly_kmeans()`](https://glycoverse.github.io/glystats/reference/gly_kmeans.html).
  With at least two training profiles, each sample (variable map) or
  variable (sample map) is centered at its mean and divided by its
  sample standard deviation. Constant coordinates are centered at zero.
  A single profile is used directly.

- seed:

  Nonnegative integer seed for training and tie breaking.

- add_info:

  Whether to attach annotations for the mapped axis.

- log_transform:

  `NULL` (default) uses `metadata(exp)$scale` to avoid logging data
  twice. `TRUE` requests the method's log transformation for raw data;
  if the input is already on `"log"`, `"log2"`, `"log10"`, or `"logx"`,
  it warns and uses the supplied values unchanged. `FALSE` always uses
  the supplied values unchanged. This argument must be named when it
  follows `...`.

- plot_width, plot_height:

  Plot dimensions in inches.

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Examples

``` r
blueprint(step_som(grid = c(3, 3)) |> step_filter_cluster(clusters = c(1, 2)))
#> Blueprint (root accepts exp)
#> └─ node_1  step_som(grid = c(3, 3)) (cluster)
#>   └─ node_2  step_filter_cluster(clusters = c(1, 2)) (exp)
```
