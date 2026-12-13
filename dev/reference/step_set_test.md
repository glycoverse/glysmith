# Test correlated sets of variables

Fit a two-group Hotelling test to each supplied or automatically
constructed set. The tables `set_test_sets` and `set_test_members`
describe joint tests and member effects respectively. Significance is
defined at the set level.

## Usage

``` r
step_set_test(
  .upstream = NULL,
  ...,
  sets = NULL,
  group_col = "group",
  subject_col = NULL,
  method = "hotelling",
  p_adj_method = "BH",
  threshold = 0.9,
  correlation = "pearson",
  clustering = "connected",
  within = NULL,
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

- sets:

  A uniquely named list of character vectors defining custom sets. When
  `NULL` (the default), correlated sets are constructed automatically
  from `exp` using `threshold`, `correlation`, `clustering`, and
  `within`.

- group_col:

  A character string naming the two-level grouping column in sample
  information. Default is `"group"`.

- subject_col:

  An optional character string naming subject identifiers. When
  supplied, one-sample Hotelling tests are applied to paired
  test-minus-reference difference vectors. Otherwise independent
  two-sample Hotelling tests are used.

- method:

  Statistical method. Currently only `"hotelling"` is supported.

- p_adj_method:

  A character string specifying the method used to adjust set-level
  p-values. See
  [`stats::p.adjust()`](https://rdrr.io/r/stats/p.adjust.html). Default
  is `"BH"`. If `NULL`, no adjustment is performed.

- threshold:

  A numeric correlation threshold between 0 and 1 used when `sets` is
  `NULL`. Variables are linked only when their correlation is strictly
  greater than this value. Default is `0.9`.

- correlation:

  Correlation coefficient used when `sets` is `NULL`. Either `"pearson"`
  (default) or `"spearman"`.

- clustering:

  How correlated variables are grouped when `sets` is `NULL`.
  `"connected"` (default) allows transitive chaining; `"complete"`
  requires every pair in a set to exceed `threshold`.

- within:

  Optional variable-information columns defining strata within which
  automatic sets are constructed, such as
  `c("protein", "protein_site")`.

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
blueprint(step_set_test(threshold = 0.8) |> step_bubble())
#> Blueprint (root accepts exp)
#> └─ node_1  step_set_test(threshold = 0.8) (set_test)
#>   └─ node_2  step_bubble() (terminal)
```
