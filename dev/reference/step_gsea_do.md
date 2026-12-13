# Gene set enrichment analysis with DO

Rank the complete set of tested proteins before enrichment. This is a
shortcut for
[`step_enrich()`](https://glycoverse.github.io/glysmith/dev/reference/step_enrich.md)
with `method = "gsea"` and `database = "DO"`. Connect it to a two-group
protein-annotated fit. It writes the `gsea_do` table and optionally a
plot with the same key.

## Usage

``` r
step_gsea_do(
  .upstream = NULL,
  ...,
  scope = "protein",
  by = NULL,
  plot_type = "dotplot",
  plot_width = 7,
  plot_height = 7,
  rank_by = "signed_log10p",
  aggr = "median",
  ont = "HDO",
  organism = "hsa",
  p_adj_method = "BH",
  p_cutoff = 0.05,
  min_gs_size = 10,
  max_gs_size = 500,
  exponent = 1,
  eps = 1e-10,
  seed = FALSE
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

- plot_type:

  One of `"dotplot"`, `"barplot"`, `"network"` or `"none"`. Use `"none"`
  for tables only.

- plot_width, plot_height:

  Width and height of the plot in inches.

- rank_by:

  GSEA ranking statistic. One of `"signed_log10p"`, `"log2fc"`,
  `"abs_log2fc"`, `"log10p"`, and `"log2fc_log10p"`.

- aggr:

  How to combine GSEA scores for the same protein. One of `"median"`,
  `"mean"`, and `"max"`.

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

- min_gs_size:

  Minimum gene-set size.

- max_gs_size:

  Maximum gene-set size.

- exponent:

  GSEA weighting exponent.

- eps:

  Epsilon used for GSEA p-value calculation.

- seed:

  Whether to set a random seed in GSEA.

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Examples

``` r
blueprint(step_dea_limma() |> step_gsea_do())
#> Blueprint (root accepts exp)
#> └─ node_1  step_dea_limma() (contrast)
#>   └─ node_2  step_gsea_do() (terminal)
step_gsea_do(scope = "glycan_trait", by = "trait")
#> <step "step_gsea_do(scope = \"glycan_trait\", by = \"trait\")"> DO GSEA by
#> glycan trait
```
