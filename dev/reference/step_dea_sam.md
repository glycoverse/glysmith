# Compare two independent groups with SAM

Store scores, q-values, calls and exclusions in `sam` and the
permutation FDR grid in `sam_thresholds`. Use
[`step_filter_calls()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_calls.md)
to choose a fitted delta or apply a feature-level q-value cutoff.

## Usage

``` r
step_dea_sam(
  .upstream = NULL,
  ...,
  group_col = "group",
  ref_group = NULL,
  delta = NULL,
  n_perm = 100L,
  s0 = NULL,
  seed = 1L,
  add_info = TRUE,
  log_transform = NULL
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

- group_col:

  A character string specifying the column name in sample information
  that contains group labels. Default is "group".

- ref_group:

  A character string specifying the reference group. If NULL (default),
  the first level of the group factor is used as the reference. Only
  used for two-group comparisons.

- delta:

  A positive threshold or a vector of distinct positive thresholds for
  the departure of ordered scores from their permutation expectations.
  The default, `NULL`, returns the ten grid entries chosen by
  [`siggenes::samControl()`](https://rdrr.io/pkg/siggenes/man/samControl.html).
  Supply one value to call individual features. With a grid, `called` is
  `NA` for every feature.

- n_perm:

  Requested number of label permutations, at least two. Uses all
  allocations if fewer exist. For more than 30,000 possible allocations,
  siggenes can draw the same allocation more than once.

- s0:

  Nonnegative regularization constant in analysis units. By default
  siggenes estimates it across features. This requires at least 25
  distinct testable standard errors and variation in the scores used to
  estimate it. A prespecified value also permits analysis of smaller
  panels with at least two testable features.

- seed:

  Nonnegative integer seed for the permutations. The caller's
  random-number state is restored after fitting.

- add_info:

  A logical value. If TRUE (default), variable information from the
  experiment will be added to the result tibble. If FALSE, only the
  statistical results are returned.

- log_transform:

  `NULL` (default) uses `metadata(exp)$scale` to avoid logging data
  twice. `TRUE` requests the method's log transformation for raw data;
  if the input is already on `"log"`, `"log2"`, `"log10"`, or `"logx"`,
  it warns and uses the supplied values unchanged. `FALSE` always uses
  the supplied values unchanged. This argument must be named when it
  follows `...`.

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Examples

``` r
blueprint(step_dea_sam(delta = 1) |> step_filter_calls())
#> Blueprint (root accepts exp)
#> └─ node_1  step_dea_sam(delta = 1) (sam)
#>   └─ node_2  step_filter_calls() (exp)
```
