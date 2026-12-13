# Reconstruct one biosynthesis network across all input glycans

Combine all unique non-missing glycan structures across proteins, sites
and samples in one directed graph. The `biosynthesis_network` data
object is an igraph. The `biosynthesis_nodes`, `biosynthesis_edges` and
`biosynthesis_features` tables link intermediates, reactions and input
variables. The feature table keeps the original structure and links it
to each matching target node. When known enzyme rules resolve a generic
sugar to a more specific residue, `match_type` is `"compatible"`.
Multiple possible targets produce multiple rows for that input feature.
Unsupported or unreachable structures remain visible as targets without
an inferred pathway. Rows missing structures appear only in the feature
table. If all structures are missing the step is skipped.

## Usage

``` r
step_biosynthesis_network(
  .upstream = NULL,
  ...,
  method = c("virtual", "known"),
  enzymes = NULL,
  max_steps = NULL,
  max_virtual_steps = 0L,
  annotate_enzymes = FALSE,
  plot = c("auto", "cartoons", "overview", "none"),
  show_enzyme = TRUE,
  show_linkage = FALSE,
  plot_width = 12,
  plot_height = 9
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

- method:

  Use `"virtual"` for structure-driven paths with
  [`glyenzy::trace_biosynthesis_virtual()`](https://glycoverse.github.io/glyenzy/reference/trace_biosynthesis_virtual.html)
  or `"known"` for the human enzyme rules in
  [`glyenzy::trace_biosynthesis()`](https://glycoverse.github.io/glyenzy/reference/trace_biosynthesis.html).
  Virtual edges indicate structural possibilities. Neither method
  establishes activity or flux.

- enzymes:

  A character vector of concrete gene symbols or abstract activity
  names, or a list of
  [`enzyme()`](https://glycoverse.github.io/glyenzy/reference/enzyme.html)
  objects. Concrete and abstract enzymes cannot be mixed. If `NULL`
  (default), all available concrete enzymes will be used.

- max_steps:

  Integer, maximum number of enzymatic steps to search, or `NULL` to
  infer it from the largest target glycan. The inferred value is the
  maximum monosaccharide and substituent count plus 4 for N-glycans, and
  the maximum count minus 1 for other glycans.

- max_virtual_steps:

  Maximum virtual fallback steps in known-enzyme tracing. The default
  zero limits inference to curated reactions.

- annotate_enzymes:

  Annotate virtual edges with candidate enzymes.

- plot:

  Use glycan cartoons for small single-root graphs and a compact
  overview otherwise (`"auto"`), request `"cartoons"` or `"overview"`
  explicitly, or select `"none"` for tables and the graph only.

- show_enzyme, show_linkage:

  Show reaction labels or linkage annotations on the cartoon plot.

- plot_width, plot_height:

  Figure dimensions in inches.

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Examples

``` r
blueprint(step_biosynthesis_network())
#> Blueprint (root accepts exp)
#> └─ node_1  step_biosynthesis_network() (terminal)
blueprint(step_biosynthesis_network(method = "known", max_virtual_steps = 1))
#> Blueprint (root accepts exp)
#> └─ node_1  step_biosynthesis_network(method = "known", max_virtual_steps = 1) (terminal)
```
