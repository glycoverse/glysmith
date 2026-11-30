# Step: Cox Proportional Hazards Model

Perform survival analysis by fitting a Cox proportional hazards model
using
[`glystats::gly_cox()`](https://glycoverse.github.io/glystats/reference/gly_cox.html)
for each variable. This step identifies variables associated with
survival outcomes. The upstream step supplies the experiment.

## Usage

``` r
step_cox(
  .upstream = NULL,
  ...,
  time_col = "time",
  event_col = "event",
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

- time_col:

  Column name in sample information containing survival time. Default is
  "time".

- event_col:

  Column name in sample information containing event indicator (1 for
  event, 0 for censoring). Default is "event".

- p_adj_method:

  Method for adjusting p-values. See `p.adjust.methods`. Default is
  "BH". If NULL, no adjustment is performed.

- add_info:

  A logical value. If TRUE (default), variable information from the
  experiment will be added to the result tibble. If FALSE, only the Cox
  model results are returned.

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

## See also

[`glystats::gly_cox()`](https://glycoverse.github.io/glystats/reference/gly_cox.html),
[`survival::coxph()`](https://rdrr.io/pkg/survival/man/coxph.html)

## Examples

``` r
step_cox()
#> <step "step_cox()"> Cox proportional hazards model
step_cox(time_col = "survival_time", event_col = "death")
#> <step "step_cox(time_col = \"survival_time\", event_col = \"death\")"> Cox
#> proportional hazards model
```
