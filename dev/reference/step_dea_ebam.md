# Compare two independent groups with EBAM

Store score tails, posterior probabilities, local FDR and exclusions in
`ebam`. The `ebam_thresholds` table reports permutation FDR for each
fitted posterior threshold. Connect
[`step_filter_calls()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_calls.md)
to retain calls.

## Usage

``` r
step_dea_ebam(
  .upstream = NULL,
  ...,
  group_col = "group",
  ref_group = NULL,
  posterior_threshold = 0.9,
  n_perm = 100L,
  a0 = NULL,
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

- posterior_threshold:

  One posterior probability in `(0, 1]` (default 0.9), or a vector of
  distinct probabilities for comparing thresholds. For one threshold,
  `called` identifies features in the selected score tails. For a
  vector, `called` is `NA` and `thresholds` reports each choice.

- n_perm:

  Requested number of label permutations, at least two. Uses all
  allocations if fewer exist. For more than 30,000 possible allocations,
  siggenes can draw the same allocation more than once.

- a0:

  Positive regularization constant in analysis units. The default uses
  the median Welch standard error of the tested features
  (`quan.a0 = 0.5` in siggenes). A positive constant keeps scores
  defined when a permutation has zero within-group variance.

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
blueprint(step_dea_ebam(posterior_threshold = 0.9) |> step_filter_calls())
#> Blueprint (root accepts exp)
#> └─ node_1  step_dea_ebam(posterior_threshold = 0.9) (ebam)
#>   └─ node_2  step_filter_calls() (exp)
```
