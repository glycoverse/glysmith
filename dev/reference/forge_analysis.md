# Perform the Whole Analysis Pipeline

This function performs a comprehensive analysis for group comparison.

## Usage

``` r
forge_analysis(
  exp,
  blueprint = blueprint_default(),
  group_col = "group",
  on_progress = NULL,
  workers = 1L,
  pool = NULL,
  cache = NULL
)
```

## Arguments

- exp:

  A
  [`glyexp::GlycomicSE()`](https://glycoverse.github.io/glyexp/reference/GlycomicSE.html)
  or
  [`glyexp::GlycoproteomicSE()`](https://glycoverse.github.io/glyexp/reference/GlycoproteomicSE.html)
  object.

- blueprint:

  A `glysmith_blueprint` object. Default is
  [`blueprint_default()`](https://glycoverse.github.io/glysmith/dev/reference/blueprint_default.md).

- group_col:

  Column name of group information in the sample information. Used for
  various analyses. Default is "group".

- on_progress:

  Optional function called synchronously with one named list per
  progress event. Each event contains the node `id`, its one-based
  `index` in the execution plan, the `total` number of nodes, and the
  same `step`, `label`, `parent`, `route`, `status` and `reason` fields
  as `meta$nodes[[id]]`. A `"running"` event precedes evaluation,
  including condition checks. Each node has one final event with status
  `"success"`, `"failed"`, `"skipped"` or `"blocked"`. Blocked and
  cached nodes emit only the final event. Retries occur within a single
  pair of events. The callback's return value is ignored. Callback
  errors stop the analysis.

- workers:

  A positive integer or `"auto"`. The default, `1L`, runs steps
  sequentially in the current R session. Higher values allow up to that
  many local R workers to run independent steps concurrently. Use
  `"auto"` to let glysmith decide whether to use up to four workers.
  Parallel execution requires the optional package `mirai` (\>= 2.6.0).
  Automatic selection also uses `parallelly` and `ps` to check available
  resources.

- pool:

  Optional reusable pool created by
  [`forge_pool()`](https://glycoverse.github.io/glysmith/dev/reference/forge_pool.md).
  Omit `workers` to use the pool directly or set `workers = "auto"` to
  let glysmith use some or all of the workers or run locally. The pool
  stays open until you call
  [`close_pool()`](https://glycoverse.github.io/glysmith/dev/reference/forge_pool.md).

- cache:

  Optional in-memory cache created by
  [`forge_cache()`](https://glycoverse.github.io/glysmith/dev/reference/forge_cache.md).
  Pass the same object across runs to reuse unchanged steps. By default
  each call runs the full blueprint.

## Value

A `glysmith_result` object, with the following components:

- `exp`: the input experiment for multiple entry routes. A single route
  returns its last main-route experiment, or NULL if its producer did
  not succeed.

- `data`: main outputs and auxiliary objects. Node IDs identify main
  outputs and prefix auxiliary object, plot and table names.

- `plots`: a named list of ggplot objects.

- `tables`: a named list of tibbles.

- `meta`: a named list of metadata, containing:

  - `explanation`: a named character vector or list of explanations for
    each plot and table, with keys like `tables$node_1__summary`.

  - `steps`: a character vector of the steps of the analysis.

  - `nodes`: each step's producer, route, status and reason, plus a
    logical `cached` flag when a cache is supplied.

  - `logs`: the messages and outputs from each step.

  - `execution`: for `workers = "auto"` only, the selected `workers`
    (one means local), a `reason`, and estimated seconds for `serial`,
    the best parallel candidate (`parallel`) and the selected time
    saving (`saving`). Unavailable estimates are `NA`.

- `blueprint`: the blueprint used for the analysis.

## Details

Independent entry routes and branches created by
[`fork()`](https://glycoverse.github.io/glysmith/dev/reference/fork.md)
or [`br()`](https://glycoverse.github.io/glysmith/dev/reference/br.md)
can run concurrently. A step becomes eligible as soon as its parent
succeeds. Steps before the first split run in the current session while
workers load packages. A linear blueprint uses no workers. Each worker
receives a copy of its input. Without a pool, workers start and stop
within this call.

With `workers = "auto"`, glysmith estimates the cost of each branch
using recent successful steps in this R session, including manual runs.
It runs locally when timings or resource information are missing, or
when the estimated savings are too small to justify parallel execution.
The decision is made once per call. No extra trial analysis is run. See
[`vignette("blueprint")`](https://glycoverse.github.io/glysmith/dev/articles/blueprint.md)
for the decision rules.

With a cache, only the remaining steps enter the scheduling decision.
Reused steps emit a single `"success"` event with `cached = TRUE`. Other
events have `cached = FALSE` when a cache is supplied.

In parallel, `on_progress` runs in the calling session and events for
different nodes may interleave. Indices and returned results retain
blueprint order. Use [`set.seed()`](https://rdrr.io/r/base/Random.html)
before the call for reproducible random draws. Automatic mode assigns
seeds by node index for both local and parallel execution. Explicit
worker counts can use different random draws.

## Examples

``` r
bp <- blueprint(subset = step_filter_col(NULL, group %in% c("H", "C")))
result <- forge_analysis(
  glyexp::real_experiment2,
  bp,
  on_progress = function(event) message(event$id, " ", event$status)
)
#> node_1 running
#> node_1 success
branches <- blueprint(step_filter_col(NULL, group == "H"),
                      step_filter_col(NULL, group == "C"))
fit <- forge_analysis(glyexp::real_experiment2, branches, workers = "auto")
fit$meta$execution
#> $workers
#> [1] 1
#> 
#> $reason
#> [1] "insufficient timing history"
#> 
#> $serial
#> [1] NA
#> 
#> $parallel
#> [1] NA
#> 
#> $saving
#> [1] 0
#> 

if (FALSE) { # \dontrun{
exp <- glyexp::real_experiment2
result <- forge_analysis(exp)
print(result)
result <- forge_analysis(exp, workers = 2)
} # }
```
