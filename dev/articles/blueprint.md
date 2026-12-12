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
| Preprocessing, row and column filtering, structure inference, traits, motifs | Experiment | Transformed experiment |
| Limma, t-test, Wilcoxon | Experiment | Contrast fit |
| ANOVA, Kruskal–Wallis | Experiment | Omnibus fit |
| [`step_filter_sig_vars()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_sig_vars.md) | Either fit | Filtered experiment |
| [`step_volcano()`](https://glycoverse.github.io/glysmith/dev/reference/step_volcano.md) | Contrast fit with abundance fold changes | Terminal plot |
| Enrichment | Fit and its bound experiment | Terminal analysis |
| [`step_sig_boxplot()`](https://glycoverse.github.io/glysmith/dev/reference/step_sig_boxplot.md) | Filtered experiment from [`step_filter_sig_vars()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_sig_vars.md) | Terminal plot |
| QC, PCA and other dimension reduction, heatmap, ROC, correlation, Cox and other summaries | Experiment (including filtered) | Terminal analysis |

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
boxplots with more than 25 retained rows require unique fitted variable
names for ranking.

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

Here’s the full lineup of available step functions:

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
| **Differential Analysis** |  |  |  |
| [`step_dea_limma()`](https://glycoverse.github.io/glysmith/dev/reference/step_dea_limma.md) | Differential expression analysis using limma | No | GP/G |
| [`step_dea_ttest()`](https://glycoverse.github.io/glysmith/dev/reference/step_dea_ttest.md) | Differential expression analysis using t-test | No | GP/G |
| [`step_dea_anova()`](https://glycoverse.github.io/glysmith/dev/reference/step_dea_anova.md) | Differential expression analysis using ANOVA | No | GP/G |
| [`step_dea_wilcox()`](https://glycoverse.github.io/glysmith/dev/reference/step_dea_wilcox.md) | Differential expression analysis using Wilcoxon test | No | GP/G |
| [`step_dea_kruskal()`](https://glycoverse.github.io/glysmith/dev/reference/step_dea_kruskal.md) | Differential expression analysis using Kruskal-Wallis test | No | GP/G |
| [`step_filter_sig_vars()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_sig_vars.md) | Filter the fitted experiment by significance | No | GP/G |
| **Visualization** |  |  |  |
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
| **Correlation & Enrichment** |  |  |  |
| [`step_correlation()`](https://glycoverse.github.io/glysmith/dev/reference/step_correlation.md) | Pairwise correlation analysis | No | GP/G |
| [`step_sig_enrich_go()`](https://glycoverse.github.io/glysmith/dev/reference/step_sig_enrich_go.md) | GO enrichment analysis on DE variables | No | GP |
| [`step_sig_enrich_kegg()`](https://glycoverse.github.io/glysmith/dev/reference/step_sig_enrich_kegg.md) | KEGG enrichment analysis on DE variables | No | GP |
| [`step_sig_enrich_reactome()`](https://glycoverse.github.io/glysmith/dev/reference/step_sig_enrich_reactome.md) | Reactome enrichment analysis on DE variables | No | GP |
| [`step_sig_enrich_ncg()`](https://glycoverse.github.io/glysmith/dev/reference/step_sig_enrich_ncg.md) | NCG enrichment analysis on DE variables | No | GP |
| [`step_sig_enrich_wp()`](https://glycoverse.github.io/glysmith/dev/reference/step_sig_enrich_wp.md) | WikiPathways enrichment analysis on DE variables | No | GP |
| [`step_sig_enrich_do()`](https://glycoverse.github.io/glysmith/dev/reference/step_sig_enrich_do.md) | Disease Ontology enrichment analysis on DE variables | No | GP |
| **Advanced Analysis** |  |  |  |
| [`step_infer_structure()`](https://glycoverse.github.io/glysmith/dev/reference/step_infer_structure.md) | Infer glycan structures from glycan compositions | No | GP/G |
| [`step_derive_traits()`](https://glycoverse.github.io/glysmith/dev/reference/step_derive_traits.md) | Calculate glycan derived traits | **Yes** | GP/G |
| [`step_quantify_motifs()`](https://glycoverse.github.io/glysmith/dev/reference/step_quantify_motifs.md) | Quantify a custom set of glycan motifs | **Yes** | GP/G |
| [`step_quantify_dynamic_motifs()`](https://glycoverse.github.io/glysmith/dev/reference/step_quantify_dynamic_motifs.md) | Quantify dynamic glycan motifs | **Yes** | GP/G |
| [`step_quantify_branch_motifs()`](https://glycoverse.github.io/glysmith/dev/reference/step_quantify_branch_motifs.md) | Quantify N-glycan branch motifs | **Yes** | GP/G |
| [`step_roc()`](https://glycoverse.github.io/glysmith/dev/reference/step_roc.md) | ROC analysis for biomarker discovery | No | GP/G |
| **Survival Analysis** |  |  |  |
| [`step_cox()`](https://glycoverse.github.io/glysmith/dev/reference/step_cox.md) | Cox proportional hazards model | No | GP/G |

*GP: glycoproteomics, G: glycomics*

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
