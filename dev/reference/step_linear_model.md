# Fit a formula-based linear model

Fit
[`glystats::gly_linear_model()`](https://glycoverse.github.io/glystats/reference/gly_linear_model.html)
and store one row per feature and term in `linear_model`. Use
[`step_filter_sig_vars()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_sig_vars.md)
with `term` to select a coefficient or named contrast. A model
coefficient need not be a fold change.

## Usage

``` r
step_linear_model(
  .upstream = NULL,
  ...,
  formula = ~group,
  contrasts = NULL,
  p_adj_method = "BH",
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

- formula:

  One-sided formula over sample annotations. A string such as
  `"~ group * time + age"` is also accepted for simple model terms.

- contrasts:

  An optional uniquely named character vector of limma-style contrast
  expressions. Use backticks around non-syntactic coefficient names,
  such as `` `treatmentB:timeT2` ``.

- p_adj_method:

  A character string specifying the method used to adjust p-values
  within each coefficient or contrast. See
  [`stats::p.adjust()`](https://rdrr.io/r/stats/p.adjust.html) for
  available methods. If `NULL`, no adjustment is performed.

- add_info:

  A logical value. If `TRUE` (default), variable information from the
  experiment is added to the tidy result.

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
blueprint(step_linear_model(formula = ~ group + age) |>
  step_filter_sig_vars(term = "age"))
#> Blueprint (root accepts exp)
#> └─ node_1  step_linear_model(formula = ~group + age) (linear_model)
#>   └─ node_2  step_filter_sig_vars(term = "age") (filtered_exp)
```
