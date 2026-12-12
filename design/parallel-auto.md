# Choosing a process count for a blueprint

This is a design proposal for glysmith. The benchmark includes an offline
prototype. The public API and the sequential default are unchanged.

## Decision before execution

1. Keep an explicit integer or an explicit pool authoritative. An opt-in
   `workers = "auto"` could allow the planner to run locally or use up to the
   size of a supplied pool. That combination needs an explicit exception to
   today's argument validation. A busy, unavailable or closed pool is still
   an error. Never create a second pool to supplement a supplied one.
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
5. Expose the decision, estimated saving, uncertainty and limiting factor.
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
can overlap the prefix. An initialized pool may still lack step-specific
packages. For a known batch, compare the sum of per-analysis savings with
one pool's startup and shutdown, accounting for time spent on earlier local
analyses while the pool warms. Skip local-only plans when dispatching to
the pool. Avoid predicting savings from unspecified future runs. For a
caller-owned pool, leave the lifetime under the caller's control.

## Updating estimates

- Keep a bounded history in session memory. Key by step type, cost-relevant
  parameters, package versions, experiment class, dimensions after filtering,
  missingness, group and contrast counts. Exclude raw data and expressions.
  Never force an arbitrary expression to obtain a cost estimate.
- Track local compute, remote compute and submit-to-receipt latency
  separately. Parallel node intervals overlap. Adding them together gives
  neither wall time nor a reliable serial baseline. Track first use and
  sustained throughput separately. Ignore skipped, blocked and failed runs.
- Once comparable local and remote observations exist, replace generic
  multipliers with those per-step measurements. For a shared prefix, also
  compare elapsed time minus the prefix. This helps distinguish faster
  concurrent execution from changes in preprocessing time.
- Use robust recent estimates and prefer serial if uncertainty spans the
  required gain. Downweight older timings when CPU load or memory pressure
  changes. A recent regression should suspend automatic dispatch until the
  next estimate supports it. Keep manual overrides available.
- Before exposing automatic scheduling, define a common per-node seed
  policy for both execution modes under auto. The current serial and
  parallel modes can draw different random numbers. Test explicit seeds,
  user-defined steps, cancellation, nested forks and resource limits.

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
Before enabling this in the package, validate across held-out blueprint
families, machines and load levels, including the first run and the choice
among several worker counts.
