# Over-representation analysis with DO

Select proteins by adjusted p-value and log2 fold change. This is a
shortcut for
[`step_enrich()`](https://glycoverse.github.io/glysmith/dev/reference/step_enrich.md)
with `method = "ora"` and `database = "DO"`. Connect it to a two-group
protein-annotated fit. It writes the `do` table and optionally a plot
with the same key.

## Usage

``` r
step_sig_enrich_do(
  .upstream = NULL,
  ...,
  scope = "protein",
  by = NULL,
  universe = "all",
  plot_type = "dotplot",
  plot_width = 7,
  plot_height = 7,
  dea_p_cutoff = 0.05,
  dea_log2fc_cutoff = c(-1, 1),
  ont = "HDO",
  organism = "hsa",
  p_adj_method = "BH",
  p_cutoff = 0.05,
  q_cutoff = 0.2,
  min_gs_size = 10,
  max_gs_size = 500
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

- scope:

  Analysis scope: `"protein"` for protein-centric enrichment or
  `"glycan_trait"` for glycan-trait-centric enrichment.

- by:

  Optional name of a grouping column in the differential results. Only
  used with `scope = "glycan_trait"`.

- universe:

  Background for ORA. Use `"all"` for the database default or
  `"detected"` for proteins detected in the input experiment.

- plot_type:

  One of `"dotplot"`, `"barplot"`, `"network"` or `"none"`. Use `"none"`
  for tables only.

- plot_width, plot_height:

  Width and height of the plot in inches.

- dea_p_cutoff:

  P-value cutoff used to select proteins for ORA.

- dea_log2fc_cutoff:

  Log2 fold-change cutoffs used to select proteins for ORA. The value
  must contain a negative and a positive boundary.

- ont:

  Ontology used by GO or DO. It defaults to `"MF"` for GO and `"HDO"`
  for DO.

- organism:

  Organism passed to the selected database. Defaults are `"hsa"` for
  KEGG and DO, `"human"` for Reactome, and `"Homo sapiens"` for
  WikiPathways.

- p_adj_method:

  P-value adjustment method passed to the enrichment backend.

- p_cutoff:

  P-value cutoff passed to the enrichment backend.

- q_cutoff:

  Q-value cutoff passed to the enrichment backend for ORA.

- min_gs_size:

  Minimum gene-set size.

- max_gs_size:

  Maximum gene-set size.

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Examples

``` r
blueprint(step_dea_limma() |> step_sig_enrich_do())
#> Blueprint (root accepts exp)
#> └─ node_1  step_dea_limma() (contrast)
#>   └─ node_2  step_sig_enrich_do() (terminal)
step_sig_enrich_do(scope = "glycan_trait", by = "trait")
#> <step "step_sig_enrich_do(scope = \"glycan_trait\", by = \"trait\")"> DO ORA by
#> glycan trait
```
