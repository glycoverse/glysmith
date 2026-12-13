# Custom Blueprint

``` r

library(glysmith)
```

A blueprint is simply an analytical plan that tells
[`forge_analysis()`](https://glycoverse.github.io/glysmith/dev/reference/forge_analysis.md)
what to do. By default,
[`forge_analysis()`](https://glycoverse.github.io/glysmith/dev/reference/forge_analysis.md)
runs a default blueprint:

``` r

blueprint_default()
#> Blueprint (root accepts exp)
#> └─ node_1  step_preprocess() (exp)
#>   ├─ node_2  step_dea_limma() [abundances] (contrast)
#>   │ ├─ node_3  step_volcano() [abundances] (terminal)
#>   │ └─ node_4  step_filter_sig_vars() [abundances] (filtered_exp)
#>   │   └─ node_5  step_heatmap() [abundances] (terminal)
#>   └─ node_6  step_pca() [scores] (terminal)
```

This vignette shows you how to build your own blueprint for custom
analyses.

**Heads up:** Before diving into the details of manual blueprint
creation, you might want to try having an LLM generate one for you with
[`inquire_blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/inquire_blueprint.md).
Check out [this
vignette](https://glycoverse.github.io/glysmith/articles/ai.html) for
the details.

## Connect steps by their outputs

Each top-level route in
[`blueprint()`](https://glycoverse.github.io/glysmith/dev/reference/blueprint.md)
begins on the experiment supplied to `forge_analysis(exp, bp)`. The
native R pipe `|>` passes a route to the first argument of the next
call. Write the full name of every analysis option. A misspelled option
fails when the step is constructed. In this blueprint, preprocessing
runs once, and both branches receive the same limma fit.

``` r

bp <- blueprint(
  step_preprocess() |>
  step_dea_limma() |>
  fork(
    step_volcano(),
    step_filter_sig_vars() |> step_heatmap()
  )
)
print(bp)
#> Blueprint (root accepts exp)
#> └─ node_1  step_preprocess() (exp)
#>   └─ node_2  step_dea_limma() (contrast)
#>     ├─ node_3  step_volcano() (terminal)
#>     └─ node_4  step_filter_sig_vars() (filtered_exp)
#>       └─ node_5  step_heatmap() (terminal)
```

The first argument to
[`fork()`](https://glycoverse.github.io/glysmith/dev/reference/fork.md)
supplies every branch. Give a branch a name to identify it in the
printed tree and in the result. You can also save an unbound route and
use it wherever a branch accepts that input.

``` r

selected <- step_filter_sig_vars() |> step_heatmap()
independent <- blueprint(
  limma = step_preprocess() |> step_dea_limma(),
  ttest = step_preprocess() |> step_dea_ttest()
)
shared <- blueprint(
  step_preprocess() |>
  fork(
    limma = step_dea_limma() |> fork(step_volcano(), selected),
    ttest = step_dea_ttest() |> fork(step_volcano(), selected)
  )
)
print(shared)
#> Blueprint (root accepts exp)
#> └─ node_1  step_preprocess() (exp)
#>   ├─ node_2  step_dea_limma() [limma] (contrast)
#>   │ ├─ node_3  step_volcano() [limma] (terminal)
#>   │ └─ node_4  step_filter_sig_vars() [limma] (filtered_exp)
#>   │   └─ node_5  step_heatmap() [limma] (terminal)
#>   └─ node_6  step_dea_ttest() [ttest] (contrast)
#>     ├─ node_7  step_volcano() [ttest] (terminal)
#>     └─ node_8  step_filter_sig_vars() [ttest] (filtered_exp)
#>       └─ node_9  step_heatmap() [ttest] (terminal)
```

The two top-level routes in `independent` each preprocess the input
experiment. In `shared`, both models receive the output of one
preprocessing step. Use a two-group experiment for the t-test. The
unbound `selected` route filters the fit from each model and sends the
selected experiment to its own heatmap.

A fork ends its route. Use
[`br()`](https://glycoverse.github.io/glysmith/dev/reference/br.md) to
attach a single side analysis and continue from the same output. The
following example reuses a complete ANOVA blueprint for both abundances
and derived traits. Its ANOVA step receives the experiment at each point
of use. The PCA side branch leaves the traits available to the second
ANOVA.

``` r

inspect_fit <- blueprint(
  step_dea_anova() |>
  fork(
    strict = step_filter_sig_vars(p_adj_cutoff = 0.01),
    selected = step_filter_sig_vars() |> step_heatmap()
  )
)
bp <- blueprint(
  step_preprocess() |>
  fork(
    abundances = inspect_fit,
    traits =
      step_derive_traits() |>
      br(name = "scores", route = step_pca()) |>
      fork(inspect_fit)
  )
)
print(bp)
#> Blueprint (root accepts exp)
#> └─ node_1  step_preprocess() (exp)
#>   ├─ node_2  step_dea_anova() [abundances] (omnibus)
#>   │ ├─ node_3  step_filter_sig_vars(p_adj_cutoff = 0.01) [abundances/strict] (filtered_exp)
#>   │ └─ node_4  step_filter_sig_vars() [abundances/selected] (filtered_exp)
#>   │   └─ node_5  step_heatmap() [abundances/selected] (terminal)
#>   └─ node_6  step_derive_traits() [traits] (exp)
#>     ├─ node_7  step_pca() [traits/scores] (terminal)
#>     └─ node_8  step_dea_anova() [traits] (omnibus)
#>       ├─ node_9  step_filter_sig_vars(p_adj_cutoff = 0.01) [traits/strict] (filtered_exp)
#>       └─ node_10  step_filter_sig_vars() [traits/selected] (filtered_exp)
#>         └─ node_11  step_heatmap() [traits/selected] (terminal)
```

| Step | Input | Main output |
|:---|:---|:---|
| Preprocessing, filtering, annotation, traits, motifs, pseudo-glycomes and product-to-substrate ratios | Experiment | Transformed experiment |
| Limma, t-test, Wilcoxon | Experiment | Contrast fit |
| ANOVA, ANCOVA, Kruskal–Wallis | Experiment | Omnibus fit |
| [`step_linear_model()`](https://glycoverse.github.io/glysmith/dev/reference/step_linear_model.md) | Experiment | Coefficients or contrasts |
| [`step_filter_sig_vars()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_sig_vars.md) | Contrast, omnibus or linear model fit | Filtered experiment |
| [`step_filter_pattern()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_pattern.md) | Pattern Hunter fit | Filtered experiment |
| [`step_filter_calls()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_calls.md) | SAM or EBAM fit | Filtered experiment |
| [`step_filter_cluster()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_cluster.md) | K-means, hierarchical clustering or SOM fit | Selected variables or samples |
| [`step_bubble()`](https://glycoverse.github.io/glysmith/dev/reference/step_bubble.md) | Contrast, omnibus, linear model, set, correlation or Cox fit | Terminal plot |
| [`step_volcano()`](https://glycoverse.github.io/glysmith/dev/reference/step_volcano.md) | Contrast fit with abundance fold changes | Terminal plot |
| ORA or GSEA | Two-group contrast fit with protein identifiers | Terminal analysis |
| [`step_sig_boxplot()`](https://glycoverse.github.io/glysmith/dev/reference/step_sig_boxplot.md) | Output of [`step_filter_sig_vars()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_sig_vars.md) or [`step_filter_pattern()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_pattern.md) | Terminal plot |
| QC, PCA and other dimension reduction, heatmap, ROC, fold changes, biosynthesis network | Experiment (including filtered) | Terminal analysis |

DEA steps fit the experiment on their incoming wire. Set cutoffs on
[`step_filter_sig_vars()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_sig_vars.md).
A fit’s `filter_*` arguments supply defaults that each filter can
override, as the `strict` branch does above. Each filter uses the exact
experiment that produced the fit. A filter that selects zero variables
succeeds and returns a zero-row experiment. Downstream analyses skip an
empty input. A skipped or failed step blocks its descendants, and
independent branches continue.

``` r

result <- forge_analysis(glyexp::real_experiment2, bp)
result$meta$nodes        # step, producer, route, status and reason
cast_data(result)        # node outputs and auxiliary objects
cast_plot(result)        # e.g. node_5__heatmap
cast_table(result)
glyvis::autoplot(cast_data(result, "node_2"))  # abundance ANOVA main test
quench_result(result, "connected-results")
polish_report(result, "connected-report.html", open = FALSE)
```

Use the printed node ID to retrieve its main output, e.g.
`cast_data(result, "node_2")`. Plot, table and auxiliary object names
start with the producing node ID and two underscores. The prepared input
is available as `cast_data(result, "root")`. For each fit, its parent ID
retrieves the experiment used to fit the model.
[`cast_exp()`](https://glycoverse.github.io/glysmith/dev/reference/cast_exp.md)
returns the last experiment on the main route, or the input if that
route only fits or plots. With multiple top-level routes,
[`cast_exp()`](https://glycoverse.github.io/glysmith/dev/reference/cast_exp.md)
returns the original input. If the single main-route producer failed or
was skipped, the main experiment is `NULL`. Significant-variable
boxplots with more than `n_top` retained rows require unique fitted
variable names for ranking.

## Label and export plots

Plotting steps that call glyvis require version 0.11.0 or later. In this
two-group example, the heatmap strip and PCA use the same colours for
each group. The AUC dot plot shows up to 15 variables with their
available 95% confidence intervals. The `roc_auc` table retains every
fitted variable.

``` r

group_colours <- c(H = "#007770", C = "#CC3300")
views <- blueprint(
  step_filter_col(NULL, group %in% c("H", "C"), .drop_levels = TRUE) |>
    step_preprocess() |>
    fork(
      step_heatmap(annotation_col = "group", annotation_palette = group_colours),
      step_pca(palette = group_colours),
      step_roc(type = "dotplot", top_n = 15, show_ci = TRUE)
    )
)
```

For ROC curves, use
[`step_roc()`](https://glycoverse.github.io/glysmith/dev/reference/step_roc.md)
to plot up to ten variables with the highest AUC. Set `show_auc = FALSE`
to keep only the variable IDs in the legend. Heatmaps and correlation
matrices use raster cells above 10,000 plotted cells by default. Set
`raster = FALSE` to keep vector tiles in a PDF.

`width` and `height` set the panel size in millimetres. `plot_width` and
`plot_height` set the whole export page in inches. When setting the page
size yourself, leave room for axes and legends around the panel.

## Choose a fit and its filter

Use a formula to test several coefficients in one model. In the example
below, the plot covers all coefficients and the heatmap uses only rows
selected by the age coefficient. Use the exact coefficient or contrast
name from the `term` column of the `linear_model` table.

``` r

adjusted <- blueprint(
  step_linear_model(formula = ~ group + age) |>
    fork(
      effects = step_bubble(),
      age = step_filter_sig_vars(term = "age") |> step_heatmap()
    )
)
```

For an overall group test adjusted for age, use
`step_dea_ancova(covariate_cols = "age")`. For a joint test of
correlated features, use `step_set_test() |> step_bubble()`. Each
p-value belongs to a set. The `set_test_members` table describes the
features that contributed to each test.

A named template assigns scores to the observed groups. The following
plan keeps features with a positive trend and clusters samples in a
separate branch. Set `k` in the cluster filter to select one of the
fitted tree cuts.

``` r

profiles <- blueprint(
  step_pattern_hunter(template = c(A = 0, B = 1, C = 2), method = "spearman") |>
    step_filter_pattern(direction = "positive", cor_cutoff = 0.7) |>
    step_heatmap(),
  step_hclust(on = "sample", k_values = c(2, 3)) |>
    step_filter_cluster(k = 3, clusters = c(1, 2)) |>
    step_pca()
)
```

For two independent groups, `step_dea_sam(delta = c(0.5, 1))` evaluates
two thresholds. Connect `step_filter_calls(threshold = 1)` to use the
second one, or `step_filter_calls(q_cutoff = 0.05)` to filter SAM
q-values. For EBAM, select a fitted posterior threshold with
`threshold`.

## Select glycans by their annotations

[`step_add_meta_properties()`](https://glycoverse.github.io/glysmith/dev/reference/step_add_meta_properties.md)
adds columns to the row annotations and keeps the abundance matrix
unchanged. In this example the experiment is imputed before PCA. Each
branch starts with a filter, so `NULL` takes the first argument and the
predicate follows it.

``` r

structural_groups <- blueprint(
  step_impute(method = "half_sample_min") |>
    step_add_meta_properties(mp_fns = c("nFc", "nS", "nA")) |>
    fork(
      core_fucose = step_filter_row(NULL, nFc > 0) |> step_dea_limma(),
      sialylated = step_filter_row(NULL, nS >= 2) |> step_pca(),
      branched = step_filter_row(NULL, nA >= 3) |> step_heatmap()
    )
)
```

For a structure query, use `step_filter_structure(pattern = "Fuc")`.
This selects glycans with fucose at any position. The `nFc` filter above
specifically asks for core fucose.

## Build one biosynthesis network

[`step_biosynthesis_network()`](https://glycoverse.github.io/glysmith/dev/reference/step_biosynthesis_network.md)
pools structures across all proteins and sites in the input. A shared
precursor is represented once. Run the step before any filters that
would remove glycans you want in the network.

``` r

network <- forge_analysis(
  glyexp::real_experiment2,
  blueprint(step_biosynthesis_network(plot = "overview"))
)
graph <- cast_data(network, "node_1__biosynthesis_network")
features <- cast_table(network, "node_1__biosynthesis_features")
nodes <- cast_table(network, "node_1__biosynthesis_nodes")
edges <- cast_table(network, "node_1__biosynthesis_edges")
```

Join `features$node` to `nodes$node` for input features and match
`edges$from` and `edges$to` to `nodes$name` for reactions. Rows missing
a structure stay in the feature table. A generic structure can match
several more specific targets under the known enzyme rules. These rows
share the same feature ID and carry `match_type = "compatible"`. Count
input IDs once when summarizing measurements. Unsupported or unreachable
targets remain visible in the graph. Virtual tracing infers possible
structural steps. Use `method = "known"` for the curated human enzyme
rules. Neither tracing method measures enzyme activity or flux.

## Compare enrichment across traits

ORA selects hits, whereas GSEA uses the full protein ranking. Connect
either analysis directly to the two-group fit. A trait-level analysis
ranks or selects proteins separately for each value of `by` and records
the group in `Cluster`. For glycoproteomics data with two groups and
structures, try the following plan.

``` r

by_trait <- blueprint(
  step_derive_traits() |>
    step_dea_limma() |>
    fork(
      step_sig_enrich_go(scope = "glycan_trait", by = "trait",
                         universe = "detected"),
      step_enrich(method = "gsea", database = "GO", scope = "glycan_trait",
                  by = "trait", rank_by = "log10p")
    )
)
```

For a signed ranking, use `rank_by = "signed_log10p"` with abundance
fold changes. The `"log10p"` ranking uses significance alone and also
works on log-ratio coordinates.

## Reuse steps while editing a blueprint

Create a cache once and pass it to each run of the same analysis. In
this example, changing the fold-change cutoff redraws the volcano plots.
The preprocessed experiment, limma fit and filtered experiment are
reused.

``` r

make_plan <- function(cutoff) {
  blueprint(
    step_preprocess() |>
      step_dea_limma() |>
      fork(
        step_volcano(log2fc_cutoff = cutoff),
        step_filter_sig_vars()
      )
  )
}

exp <- glyexp::real_experiment2
cache <- forge_cache()
first <- forge_analysis(exp, make_plan(1), cache = cache)
edited <- forge_analysis(exp, make_plan(2), cache = cache)
vapply(edited$meta$nodes, function(node) node$cached, logical(1))
# node_1 node_2 node_3 node_4
#   TRUE   TRUE  FALSE   TRUE
clear_cache(cache)
```

Changing an upstream setting reruns that step and every step that
depends on it. A change to the input experiment or `group_col` starts a
fresh analysis. Only successful, reusable steps from the last completed
call stay in memory. An interrupt or a progress callback error leaves
the previous cache intact. Use a separate cache for each project.

Use ordinary values for options and simple filter expressions such as
`group %in% c("H", "C")`. Inject external values with `!!` to fix them
when you build the blueprint. Steps with inputs that glysmith cannot
track, including complex predicates, unseeded stochastic models and
remote queries, run again. Clear the cache after changing global options
or other external resources that affect the analysis.

You can combine `cache` with `workers` or `pool`. Cached nodes emit a
single `"success"` event with `cached = TRUE` before the remaining steps
run. Only those remaining steps enter the automatic scheduling decision.
Omit `cache` to run the entire blueprint independently.

## Run independent steps in parallel

By default,
[`forge_analysis()`](https://glycoverse.github.io/glysmith/dev/reference/forge_analysis.md)
runs one step at a time. Install `mirai` (\>= 2.6.0) and set `workers`
to the maximum number of local R processes you want to use for analysis.

``` r

bp <- blueprint(
  step_preprocess() |>
    fork(
      scores = step_pca(),
      differential = step_dea_limma() |> step_volcano()
    )
)
set.seed(123)
result <- forge_analysis(
  glyexp::real_experiment2,
  bp,
  workers = 2,
  on_progress = function(event) message(event$id, " ", event$status)
)
```

Preprocessing runs once in the main session while the workers load
packages. PCA and limma can then run together. If limma finishes first,
the volcano plot can start while PCA is still running. Independent
top-level routes and side branches created with
[`br()`](https://glycoverse.github.io/glysmith/dev/reference/br.md)
follow the same rule. The progress callback runs in your R session.
Events can arrive out of order, so use `event$id` to track each step.
The result always follows the printed blueprint order.

Workers receive copies of their inputs, and starting R sessions takes
time. Use a small worker count for large experiments or steps that
already use multiple threads. A linear route runs in your current
session. For parallel runs, use package-qualified functions in filter
expressions and inject external values with `!!`, for example
`step_filter_col(NULL, .sample %in% !!ids)`. Each worker task gets a
separate random seed, so setting a seed reproduces a parallel run even
if steps finish in a different order. Random draws can differ from a
sequential run.

### Choose a worker count automatically

Use `workers = "auto"` when you run related blueprints repeatedly.
Install `mirai` (\>= 2.6.0), `parallelly` and `ps` to enable automatic
parallel execution. Without them, automatic mode runs locally.

``` r

bp <- blueprint(
  step_remove() |>
    fork(
      step_impute(method = "miss_forest", seed = 123),
      step_impute(method = "miss_forest", seed = 124)
    )
)
result <- forge_analysis(glyexp::real_experiment2, bp, workers = "auto")
result$meta$execution
```

The first call with unfamiliar steps runs locally. Subsequent calls can
use recent timings from successful steps, including explicit serial
runs. The history is limited to this R session. The planner compares the
input size, group counts, sampled missingness, step settings and
upstream operations. Without a cache, each call computes its own
results. A different input or an unmeasured plot transfer can lead to
another local run.

Before starting any workers, glysmith estimates how soon branches can
run and how long the longest dependency path will take. It allows for
startup, data transfer, memory, CPU limits and internal threads. A long
common prefix can cover part of startup. Two expensive branches of
similar duration are good candidates. A long step paired with a quick
filter offers little overlap.

Automatic mode considers up to four workers and respects the size of a
supplied pool. The predicted saving must exceed 15% of the serial
estimate and 0.5 seconds for a ready pool or 2 seconds for a new or
initializing pool. Among qualifying counts within 5% of the fastest
estimate, it chooses the smallest. Estimates can change with machine
load and package initialization. Use `result$meta$execution$workers` to
check the choice and `result$meta$execution$reason` to see why. The
other fields are estimates in seconds. A candidate ruled out early may
have no time estimate.

Set the same seed before each automatic run to reproduce per-node random
draws when the selected worker count changes. Switching to an explicit
worker count can change those draws.

### Reuse workers for several blueprints

When comparing several analyses in one R session, create a pool once and
pass it to each call. The example below compares two ways to analyze the
same preprocessed experiment. Each blueprint runs to completion before
the next one starts. The pool runs independent steps within each
blueprint.

``` r

compare_fits <- function(exp) {
  pool <- forge_pool(workers = 2)
  on.exit(close_pool(pool), add = TRUE)
  cleaned <- cast_exp(forge_analysis(exp, blueprint(step_preprocess())))
  plans <- list(
    contrasts = blueprint(step_pca(), step_dea_limma()),
    omnibus = blueprint(step_pca(), step_dea_anova())
  )
  lapply(plans, function(bp) forge_analysis(cleaned, bp, pool = pool))
}

results <- compare_fits(glyexp::real_experiment2)
```

Workers load glysmith and glyexp while preprocessing runs in the main
session. Subsequent calls reuse those R processes and their loaded
packages. Both blueprints compute PCA independently. To reuse PCA across
the two calls, create a single
[`forge_cache()`](https://glycoverse.github.io/glysmith/dev/reference/forge_cache.md)
before the loop and pass it to both calls with `cache = cache`.

Omit `workers` when passing `pool` to use the available workers
directly. To decide separately for each blueprint, use
`forge_analysis(cleaned, bp, pool = pool, workers = "auto")` in the
loop. An analysis that stays local leaves the pool available for the
next call. If you create the pool interactively, call `close_pool(pool)`
when you finish to free the workers and their memory. For a single run,
`workers = 2` manages startup and cleanup automatically.

## Select variables and samples

An experiment has one assay row per variable and one assay column per
sample. Use
[`step_filter_row()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_row.md)
to select variables by their annotations and
[`step_filter_col()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_col.md)
to select samples by theirs. First inspect the available annotations and
the values of interest.

``` r

exp <- glyexp::real_experiment2
#> Warning: replacing previous import 'S4Arrays::makeNindexFromArrayViewport' by
#> 'DelayedArray::makeNindexFromArrayViewport' when loading 'SummarizedExperiment'
names(SummarizedExperiment::rowData(exp))
#> [1] "glycan_composition" "glycan_structure"
names(SummarizedExperiment::colData(exp))
#> [1] "group"
table(exp$group)
#> 
#>  H  M  Y  C 
#> 26 36 35 47
```

Suppose you want variables with a recorded glycan structure and samples
from groups H or C. Start the route with `NULL` in the first argument.
The pipe then supplies the first argument to the sample filter. Pass the
experiment to
[`forge_analysis()`](https://glycoverse.github.io/glysmith/dev/reference/forge_analysis.md)
to apply both filters.

``` r

bp <- blueprint(
  step_filter_row(NULL, !is.na(glycan_structure)) |>
    step_filter_col(group %in% c("H", "C"), .drop_levels = TRUE)
)
selected <- cast_exp(forge_analysis(exp, bp))
rbind(input = dim(exp), selected = dim(selected))
#>          [,1] [,2]
#> input      66  144
#> selected   66   73
table(selected$group)
#> 
#>  H  C 
#> 26 47
```

Write annotation names without quotes and text values in quotes.
`group == "H"` keeps one group. `group %in% c("H", "C")` keeps either
group. A comma between conditions means both must be true. A missing
condition result drops the entry. To select by ID, use `.variable` for
row names or `.sample` for column names. For example, to keep the first
five sample IDs that also belong to H, use the following route.

``` r

ids <- head(colnames(exp), 5)
blueprint(step_filter_col(NULL, .sample %in% ids, group == "H"))
#> Blueprint (root accepts exp)
#> └─ node_1  step_filter_col(NULL, .sample %in% ids, group == "H") (exp)
```

When migrating from `step_subset_groups(groups = c("H", "C"))`, use
`step_filter_col(NULL, group %in% c("H", "C"), .drop_levels = TRUE)` at
the start of a route. This drops unused levels of `group` and preserves
the original factor order. If the reference group matters for a
comparison, check `levels(selected$group)`. With the default
`.drop_levels = FALSE`, unused levels remain in the factor.

## Available steps

The table lists each step and its input requirements. GP stands for
glycoproteomics and G stands for glycomics.

| Function | Description | Require Glycan Structure | Experiment Type |
|:---|:---|:--:|:--:|
| **Preprocessing** |  |  |  |
| [`step_ident_overview()`](https://glycoverse.github.io/glysmith/dev/reference/step_ident_overview.md) | Summarize the experiment (identification overview) | No | GP/G |
| [`step_plot_qc()`](https://glycoverse.github.io/glysmith/dev/reference/step_plot_qc.md) | Generate quality control plots | No | GP/G |
| [`step_preprocess()`](https://glycoverse.github.io/glysmith/dev/reference/step_preprocess.md) | Preprocess the experiment (normalization, imputation, etc.) | No | GP/G |
| [`step_zero_to_na()`](https://glycoverse.github.io/glysmith/dev/reference/step_zero_to_na.md) | Convert zeros to missing measurements | No | GP/G |
| [`step_remove()`](https://glycoverse.github.io/glysmith/dev/reference/step_remove.md) | Filter features by missingness, abundance, or variation | No | GP/G |
| [`step_normalize()`](https://glycoverse.github.io/glysmith/dev/reference/step_normalize.md) | Normalize sample abundances | No | GP/G |
| [`step_impute()`](https://glycoverse.github.io/glysmith/dev/reference/step_impute.md) | Impute missing abundances | No | GP/G |
| [`step_aggregate()`](https://glycoverse.github.io/glysmith/dev/reference/step_aggregate.md) | Combine measurements at a glycan, glycoform, or glycopeptide level | Depends on level | GP/G |
| [`step_detect_batch_effect()`](https://glycoverse.github.io/glysmith/dev/reference/step_detect_batch_effect.md) | Save a table of batch effect p-values by feature | No | GP/G |
| [`step_correct_batch_effect()`](https://glycoverse.github.io/glysmith/dev/reference/step_correct_batch_effect.md) | Correct batch effects automatically or with ComBat or limma | No | GP/G |
| [`step_transform_log()`](https://glycoverse.github.io/glysmith/dev/reference/step_transform_log.md) | Store abundances on a logarithmic scale | No | GP/G |
| [`step_coda()`](https://glycoverse.github.io/glysmith/dev/reference/step_coda.md) | Transform abundances to log-ratio coordinates for compositional data analysis | No | GP/G |
| [`step_filter_row()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_row.md) | Select variables by row annotations | No | GP/G |
| [`step_filter_col()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_col.md) | Select samples by sample annotations | No | GP/G |
| [`step_adjust_protein()`](https://glycoverse.github.io/glysmith/dev/reference/step_adjust_protein.md) | Adjust glycoform quantification by protein abundance | No | GP |
| [`step_add_site_seq()`](https://glycoverse.github.io/glysmith/dev/reference/step_add_site_seq.md) | Add sequence windows around glycosylation sites | No | GP |
| [`step_pseudo_glycome()`](https://glycoverse.github.io/glysmith/dev/reference/step_pseudo_glycome.md) | Aggregate glycopeptides into a glycan abundance experiment | No | GP |
| **Differential Analysis** |  |  |  |
| [`step_dea_limma()`](https://glycoverse.github.io/glysmith/dev/reference/step_dea_limma.md) | Differential expression analysis using limma | No | GP/G |
| [`step_dea_ttest()`](https://glycoverse.github.io/glysmith/dev/reference/step_dea_ttest.md) | Differential expression analysis using t-test | No | GP/G |
| [`step_dea_anova()`](https://glycoverse.github.io/glysmith/dev/reference/step_dea_anova.md) | Differential expression analysis using ANOVA | No | GP/G |
| [`step_dea_wilcox()`](https://glycoverse.github.io/glysmith/dev/reference/step_dea_wilcox.md) | Differential expression analysis using Wilcoxon test | No | GP/G |
| [`step_dea_kruskal()`](https://glycoverse.github.io/glysmith/dev/reference/step_dea_kruskal.md) | Differential expression analysis using Kruskal-Wallis test | No | GP/G |
| [`step_filter_sig_vars()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_sig_vars.md) | Filter the fitted experiment by significance | No | GP/G |
| [`step_dea_ancova()`](https://glycoverse.github.io/glysmith/dev/reference/step_dea_ancova.md) | Test adjusted group effects and pairwise contrasts | No | GP/G |
| [`step_linear_model()`](https://glycoverse.github.io/glysmith/dev/reference/step_linear_model.md) | Fit a formula and test coefficients or named contrasts | No | GP/G |
| [`step_set_test()`](https://glycoverse.github.io/glysmith/dev/reference/step_set_test.md) | Test correlated or user-defined feature sets jointly | No | GP/G |
| [`step_fold_change()`](https://glycoverse.github.io/glysmith/dev/reference/step_fold_change.md) | Calculate pairwise log2 fold changes | No | GP/G |
| [`step_dea_sam()`](https://glycoverse.github.io/glysmith/dev/reference/step_dea_sam.md) | Run significance analysis of microarrays | No | GP/G |
| [`step_dea_ebam()`](https://glycoverse.github.io/glysmith/dev/reference/step_dea_ebam.md) | Run empirical Bayes analysis of microarrays | No | GP/G |
| [`step_filter_calls()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_calls.md) | Select features called by SAM or EBAM | No | GP/G |
| **Visualization** |  |  |  |
| [`step_bubble()`](https://glycoverse.github.io/glysmith/dev/reference/step_bubble.md) | Display significance and effect sizes for a compatible fit | No | GP/G |
| [`step_plot_fuc_sia()`](https://glycoverse.github.io/glysmith/dev/reference/step_plot_fuc_sia.md) | Summarize fucosylation and sialylation combinations | No | GP/G |
| [`step_plot_n_glycan_profile()`](https://glycoverse.github.io/glysmith/dev/reference/step_plot_n_glycan_profile.md) | Summarize N-glycan structural features | Yes | GP/G |
| [`step_plot_o_glycan_profile()`](https://glycoverse.github.io/glysmith/dev/reference/step_plot_o_glycan_profile.md) | Summarize O-GalNAc cores | Yes | GP/G |
| [`step_plot_isomers_per_comp()`](https://glycoverse.github.io/glysmith/dev/reference/step_plot_isomers_per_comp.md) | Count isomers per composition | Yes | GP/G |
| [`step_plot_top_n_glycans()`](https://glycoverse.github.io/glysmith/dev/reference/step_plot_top_n_glycans.md) | Plot the most frequent N-glycans at glycosylation sites | Yes | GP |
| [`step_volcano()`](https://glycoverse.github.io/glysmith/dev/reference/step_volcano.md) | Create volcano plot from DEA results | No | GP/G |
| [`step_heatmap()`](https://glycoverse.github.io/glysmith/dev/reference/step_heatmap.md) | Create heatmap plot | No | GP/G |
| [`step_logo()`](https://glycoverse.github.io/glysmith/dev/reference/step_logo.md) | Create logo plot for glycosylation sites | No | GP |
| [`step_plot_glycosite_profile()`](https://glycoverse.github.io/glysmith/dev/reference/step_plot_glycosite_profile.md) | Plot distinct glycans per site and glycosylation sites per protein | No | GP |
| [`step_sig_boxplot()`](https://glycoverse.github.io/glysmith/dev/reference/step_sig_boxplot.md) | Boxplots for significant variables from DEA | No | GP/G |
| [`step_draw_glycans()`](https://glycoverse.github.io/glysmith/dev/reference/step_draw_glycans.md) | Draw SNFG cartoons for all unique glycan structures | Yes | GP/G |
| **Dimension Reduction** |  |  |  |
| [`step_pca()`](https://glycoverse.github.io/glysmith/dev/reference/step_pca.md) | Principal Component Analysis | No | GP/G |
| [`step_tsne()`](https://glycoverse.github.io/glysmith/dev/reference/step_tsne.md) | t-SNE analysis | No | GP/G |
| [`step_umap()`](https://glycoverse.github.io/glysmith/dev/reference/step_umap.md) | UMAP analysis | No | GP/G |
| [`step_plsda()`](https://glycoverse.github.io/glysmith/dev/reference/step_plsda.md) | Partial Least Squares Discriminant Analysis | No | GP/G |
| [`step_oplsda()`](https://glycoverse.github.io/glysmith/dev/reference/step_oplsda.md) | Orthogonal Partial Least Squares Discriminant Analysis | No | GP/G |
| **Profiles and clustering** |  |  |  |
| [`step_pattern_hunter()`](https://glycoverse.github.io/glysmith/dev/reference/step_pattern_hunter.md) | Find profiles correlated with a named group template | No | GP/G |
| [`step_filter_pattern()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_pattern.md) | Select features by correlation strength, sign and significance | No | GP/G |
| [`step_kmeans()`](https://glycoverse.github.io/glysmith/dev/reference/step_kmeans.md) | Cluster profiles by k-means | No | GP/G |
| [`step_hclust()`](https://glycoverse.github.io/glysmith/dev/reference/step_hclust.md) | Cluster profiles hierarchically at one or more cuts | No | GP/G |
| [`step_som()`](https://glycoverse.github.io/glysmith/dev/reference/step_som.md) | Fit a self-organizing map to abundance profiles | No | GP/G |
| [`step_filter_cluster()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_cluster.md) | Select samples or features by cluster or map unit | No | GP/G |
| **Correlation & Enrichment** |  |  |  |
| [`step_correlation()`](https://glycoverse.github.io/glysmith/dev/reference/step_correlation.md) | Pairwise correlation analysis | No | GP/G |
| [`step_enrich()`](https://glycoverse.github.io/glysmith/dev/reference/step_enrich.md) | Run ORA or GSEA for proteins or individual glycan traits | No | GP |
| [`step_gsea_go()`](https://glycoverse.github.io/glysmith/dev/reference/step_gsea_go.md) | Run GO GSEA | No | GP |
| [`step_gsea_kegg()`](https://glycoverse.github.io/glysmith/dev/reference/step_gsea_kegg.md) | Run KEGG GSEA | No | GP |
| [`step_gsea_reactome()`](https://glycoverse.github.io/glysmith/dev/reference/step_gsea_reactome.md) | Run Reactome GSEA | No | GP |
| [`step_gsea_ncg()`](https://glycoverse.github.io/glysmith/dev/reference/step_gsea_ncg.md) | Run NCG GSEA | No | GP |
| [`step_gsea_wp()`](https://glycoverse.github.io/glysmith/dev/reference/step_gsea_wp.md) | Run WikiPathways GSEA | No | GP |
| [`step_gsea_do()`](https://glycoverse.github.io/glysmith/dev/reference/step_gsea_do.md) | Run Disease Ontology GSEA | No | GP |
| [`step_sig_enrich_go()`](https://glycoverse.github.io/glysmith/dev/reference/step_sig_enrich_go.md) | GO enrichment analysis on DE variables | No | GP |
| [`step_sig_enrich_kegg()`](https://glycoverse.github.io/glysmith/dev/reference/step_sig_enrich_kegg.md) | KEGG enrichment analysis on DE variables | No | GP |
| [`step_sig_enrich_reactome()`](https://glycoverse.github.io/glysmith/dev/reference/step_sig_enrich_reactome.md) | Reactome enrichment analysis on DE variables | No | GP |
| [`step_sig_enrich_ncg()`](https://glycoverse.github.io/glysmith/dev/reference/step_sig_enrich_ncg.md) | NCG enrichment analysis on DE variables | No | GP |
| [`step_sig_enrich_wp()`](https://glycoverse.github.io/glysmith/dev/reference/step_sig_enrich_wp.md) | WikiPathways enrichment analysis on DE variables | No | GP |
| [`step_sig_enrich_do()`](https://glycoverse.github.io/glysmith/dev/reference/step_sig_enrich_do.md) | Disease Ontology enrichment analysis on DE variables | No | GP |
| **Advanced Analysis** |  |  |  |
| [`step_enhance_composition()`](https://glycoverse.github.io/glysmith/dev/reference/step_enhance_composition.md) | Refine generic compositions using database candidates | No | GP/G |
| [`step_enhance_structure()`](https://glycoverse.github.io/glysmith/dev/reference/step_enhance_structure.md) | Refine incomplete structures using database candidates | Yes | GP/G |
| [`step_add_meta_properties()`](https://glycoverse.github.io/glysmith/dev/reference/step_add_meta_properties.md) | Append structural attributes without aggregating abundances | Yes | GP/G |
| [`step_filter_structure()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_structure.md) | Retain or exclude glycans using a glyrex pattern | Yes | GP/G |
| [`step_annotate_glytoucan()`](https://glycoverse.github.io/glysmith/dev/reference/step_annotate_glytoucan.md) | Look up GlyTouCan accessions | Yes | GP/G |
| [`step_product_substrate_ratio()`](https://glycoverse.github.io/glysmith/dev/reference/step_product_substrate_ratio.md) | Compute product-to-substrate abundance ratios for selected enzymes | Yes | GP/G |
| [`step_biosynthesis_network()`](https://glycoverse.github.io/glysmith/dev/reference/step_biosynthesis_network.md) | Build one directed network across all input structures | Yes | GP/G |
| [`step_infer_structure()`](https://glycoverse.github.io/glysmith/dev/reference/step_infer_structure.md) | Infer glycan structures from glycan compositions | No | GP/G |
| [`step_derive_traits()`](https://glycoverse.github.io/glysmith/dev/reference/step_derive_traits.md) | Calculate glycan derived traits | **Yes** | GP/G |
| [`step_quantify_motifs()`](https://glycoverse.github.io/glysmith/dev/reference/step_quantify_motifs.md) | Quantify a custom set of glycan motifs | **Yes** | GP/G |
| [`step_quantify_dynamic_motifs()`](https://glycoverse.github.io/glysmith/dev/reference/step_quantify_dynamic_motifs.md) | Quantify dynamic glycan motifs | **Yes** | GP/G |
| [`step_quantify_branch_motifs()`](https://glycoverse.github.io/glysmith/dev/reference/step_quantify_branch_motifs.md) | Quantify N-glycan branch motifs | **Yes** | GP/G |
| [`step_roc()`](https://glycoverse.github.io/glysmith/dev/reference/step_roc.md) | Plot ROC curves or ranked AUC estimates with confidence intervals | No | GP/G |
| **Survival Analysis** |  |  |  |
| [`step_cox()`](https://glycoverse.github.io/glysmith/dev/reference/step_cox.md) | Cox proportional hazards model | No | GP/G |

## Choose individual preprocessing operations

Use
[`step_preprocess()`](https://glycoverse.github.io/glysmith/dev/reference/step_preprocess.md)
for glyclean’s full automatic workflow. To control the method or order,
put the individual operations directly in the blueprint. For example,
when zeros encode missing measurements, you can filter by missingness
within each group, impute the retained features, and normalize each
sample to its total abundance.

``` r

bp <- blueprint(
  step_zero_to_na() |>
  step_remove(method = "rare", prop = 0.5, by = "group") |>
  step_impute(method = "min_prob", seed = 42) |>
  step_normalize(method = "total_area") |>
  step_plot_qc(when = "post", method = "rle", by = "group")
)
```

Each cleaning step reads the experiment on its incoming connection. The
root input and intermediate experiments are available through
[`cast_data()`](https://glycoverse.github.io/glysmith/dev/reference/cast_exp.md).
Use `method = "auto"` for automatic selection within a single operation,
such as imputation. For an explicit method, use the options listed for
that method in the step help. For example,
`step_impute(method = "fw_knn", k = 3)` calls
[`glyclean::impute_fw_knn()`](https://glycoverse.github.io/glyclean/reference/impute_fw_knn.html)
with three neighbors.

Use
`step_impute(method = "dreamai", dreamai_methods = c("KNN", "MissForest"))`
when the separate DreamAI backend is already installed. Check
dependencies with `check_glysmith_deps(bp, action = "note")` for the
blueprint you plan to run. Glysmith never installs DreamAI. To customize
a missingness heatmap, use
`step_plot_qc(method = "missing_heatmap", show_colnames = FALSE)`.
