# Choosing a process count for a blueprint

Use `forge_analysis(..., workers = "auto")` to opt into automatic selection
for one blueprint at a time. The default remains sequential. The benchmark
at the end of this document contains the original offline prototype.

## Decision before execution

1. Keep an explicit integer or a pool supplied alone authoritative. With
   both `workers = "auto"` and `pool`, use at most the available pool size.
   A busy, unavailable or closed pool is an error. Never create a second
   pool to supplement a supplied one.
2. Compile the blueprint once. Walk its single-child prefix, then identify
   the independent subtrees at the first split. A linear plan stays local.
   Bound candidates by leaves, [available CPU quota](https://parallelly.futureverse.org/reference/availableCores.html),
   threads inside each step, pool size and headroom for worker memory, inputs,
   in-flight results and retained outputs. Fall back to local execution if
   resources are insufficient or the optional backend is missing.
3. Estimate serial node times from recent successful runs with comparable
   inputs. Without enough evidence, use one process and collect timings on
   that run. Do not silently execute a second copy of a real analysis.
4. For each feasible worker count, reject unprofitable plans with the
   bound below. Simulate the surviving plans and compare their estimated
   wall times with serial execution. Require a minimum gain, then choose
   the smallest qualifying count within 5% of the fastest estimate.
5. Expose the decision, estimated saving and reason in `meta$execution`.
   Keep the decision fixed during execution. Late failures or interrupts
   must follow the existing cleanup and error paths.

## Estimating elapsed time

Let `P` be the serial prefix, `W` the sum of the remaining serial node times,
`L` their longest dependency path, and `B` the remaining main-process overhead.
Given fixed task durations and no overhead, a [work and span bound](https://web.mit.edu/neboat/Public/thesis.pdf#page=39)
limits savings on `k` workers to `W - max(L, W/k)`. Reject a candidate when
even this saving cannot pay for uncovered startup, shutdown and the margin.

For remaining candidates, replay the queue in [run-nodes.R](../R/run-nodes.R).
Children of a completed node take priority over waiting siblings. After the
first split even a lone tail runs on a worker. Account for transport at each
task, including multiple copies of the same parent and returns to the caller.
Use estimated task time under contention, dispatch, serialization of inputs
and outputs, and any first load of optional packages on that worker.

```text
serial   = B + P + W
new pool = B + spawn + max(P, init) + simulated_schedule(k) + close
open     = B + max(P, residual_init) + simulated_schedule(k)
```

Startup of the [persistent workers](https://mirai.r-lib.org/reference/daemons.html)
can overlap the prefix. Each worker returns its ready timestamp, so a long
prefix does not inflate the startup estimate. The common overhead `B` is
omitted from reported estimates. For known batches, pass a shared pool
to successive calls. The caller controls its lifetime. Each call makes
its own decision without assuming any future runs.

## Updating estimates

- [Session history](../R/auto-history.R) keeps up to 256 recent keys with
  five observations per timing category. Keys hash the experiment class,
  dimensions, group sizes, sampled missingness, upstream operations, step
  type, call signature and declared dependencies. Imputation seeds can vary.
  Expressions are never evaluated to estimate cost. Dynamic arguments with
  identical syntax can therefore share a key even when their values differ.
- Use the median local step time and separate submit-to-receipt timings by
  concurrency and first use of a step type in a pool. Pool-level first use
  approximates per-worker package readiness. Ignore skipped, blocked and
  failed steps. Recent pool startup and shutdown replace the initial setup
  assumptions once a pool has initialized and closed.
- The [planner](../R/auto-plan.R) compares up to four workers subject to
  [resource limits](../R/auto-resources.R). An unmeasured plot transfer rules
  out that candidate. A known slow transfer also constrains cold predictions.
  Estimates are heuristic and do not reserve memory or predict future CPU load.
- Auto assigns seeds for both constructor arguments and execution by node
  index. Explicit worker counts retain their original random number behavior.

## Reproducing the offline evaluation

Run [benchmark-parallel.R](benchmark-parallel.R) from the checkout with the
same revision installed, mirai, igraph and the dependencies of the selected
steps. Use one invocation at a time. The script prints to the console.

```sh
Rscript design/benchmark-parallel.R warm 2 3 linear slice_small slice_large thresholds tests_small omnibus_small plots nested
Rscript design/benchmark-parallel.R warm 2 3 impute2 skew omnibus_large tests_large default structures
Rscript design/benchmark-parallel.R fresh 2 2 slice_small impute2
Rscript design/benchmark-parallel.R fresh 2 3 default impute2
Rscript design/benchmark-parallel.R fresh 4 3 impute4 impute8
Rscript design/benchmark-parallel.R warm 4 3 impute4 impute8 contrasts
```

The timer encloses `forge_analysis()`, including assembly of the result.
The main R session runs a reference first. In fresh mode every parallel call
starts and closes its workers. In warm mode the pool is shared and iteration
zero primes each blueprint. Compare that first use separately. Alternate
the order of each pair and report medians and paired wins. The linear case
is a control. The script checks successful nodes, experiment assays, group
labels, tables, graph contents and plot metadata outside the timer. It does
not test rendered images or every internal model object.

The replay compares serial with one candidate count. It uses the first timed
serial run, then scores only later pairs of that same input and blueprint.
The initial guard for plots requires serial execution until output costs are
known. The provisional contention and transfer factors in `recommend()`
are sensitivity assumptions. The trial margin is the larger of 15% of
serial elapsed time and 0.5 seconds for warm workers or 2 seconds for new
ones. Compare against always serial, always parallel and the retrospective
minimum for each pair. Inspect regressions and break down totals by workload.
Vary the assumed slowdown in `recommend()` and flag decisions that flip
with small changes. Use the measured setup in the benchmark only. A real
planner must use recent setup telemetry or a prior, since starting a pool
just to measure the cost would pay that cost even for serial decisions.
Further calibration should cover held-out blueprint families, machines
and load levels, including the first run and the choice among several
worker counts.
