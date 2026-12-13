# Enrich proteins or glycan traits by ORA or GSEA

Connect to a two-group
[`step_dea_limma()`](https://glycoverse.github.io/glysmith/dev/reference/step_dea_limma.md),
[`step_dea_ttest()`](https://glycoverse.github.io/glysmith/dev/reference/step_dea_ttest.md)
or
[`step_dea_wilcox()`](https://glycoverse.github.io/glysmith/dev/reference/step_dea_wilcox.md)
fit containing protein identifiers. Over-representation analysis (ORA)
selects hits by adjusted p-value and log2 fold change. Gene set
enrichment analysis (GSEA) ranks all tested proteins, including those
below the significance threshold. Fits without finite log2 fold changes,
including `"logx"` and unlogged raw-scale limma fits, support only GSEA
with `rank_by = "log10p"`.

## Usage

``` r
step_enrich(
  .upstream = NULL,
  ...,
  method = "ora",
  database = "GO",
  scope = "protein",
  by = NULL,
  universe = "all",
  dea_p_cutoff = 0.05,
  dea_log2fc_cutoff = c(-1, 1),
  rank_by = "signed_log10p",
  aggr = "median",
  orgdb = NULL,
  ont = NULL,
  organism = NULL,
  p_adj_method = "BH",
  p_cutoff = 0.05,
  q_cutoff = 0.2,
  min_gs_size = 10,
  max_gs_size = 500,
  exponent = 1,
  eps = 1e-10,
  seed = FALSE,
  plot_type = "dotplot",
  plot_width = 7,
  plot_height = 7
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

  Enrichment method: `"ora"` or `"gsea"`.

- database:

  Annotation database: `"GO"`, `"KEGG"`, `"Reactome"`, `"WikiPathways"`,
  `"DO"`, or `"NCG"`.

- scope:

  Analysis scope: `"protein"` for protein-centric enrichment or
  `"glycan_trait"` for glycan-trait-centric enrichment.

- by:

  Optional name of a grouping column in the differential results. Only
  used with `scope = "glycan_trait"`.

- universe:

  Background for ORA. Use `"all"` for the database default or
  `"detected"` for proteins detected in the input experiment.

- dea_p_cutoff:

  P-value cutoff used to select proteins for ORA.

- dea_log2fc_cutoff:

  Log2 fold-change cutoffs used to select proteins for ORA. The value
  must contain a negative and a positive boundary.

- rank_by:

  GSEA ranking statistic. One of `"signed_log10p"`, `"log2fc"`,
  `"abs_log2fc"`, `"log10p"`, and `"log2fc_log10p"`.

- aggr:

  How to combine GSEA scores for the same protein. One of `"median"`,
  `"mean"`, and `"max"`.

- orgdb:

  An `OrgDb` object or its package name. It defaults to `"org.Hs.eg.db"`
  for GO and NCG.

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

- exponent:

  GSEA weighting exponent.

- eps:

  Epsilon used for GSEA p-value calculation.

- seed:

  Whether to set a random seed in GSEA.

- plot_type:

  One of `"dotplot"`, `"barplot"`, `"network"` or `"none"`. Use `"none"`
  for tables only.

- plot_width, plot_height:

  Width and height of the plot in inches.

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Details

For `scope = "glycan_trait"`, each trait has its own protein list. The
`Cluster` column identifies the trait in the output. With `by = NULL`,
glyfun chooses the first available column from `glycan_structure`,
`glycan_composition`, `trait`, and `motif`. Set `by` to choose
explicitly. Results use keys such as `ora_go` and `gsea_kegg`. A search
with no enriched terms returns an empty table.

## See also

[`glyfun::enrich_glyco()`](https://glycoverse.github.io/glyfun/reference/enrich_glyco.html),
[`step_sig_enrich_go()`](https://glycoverse.github.io/glysmith/dev/reference/step_sig_enrich_go.md),
[`step_gsea_go()`](https://glycoverse.github.io/glysmith/dev/reference/step_gsea_go.md)

## Examples

``` r
blueprint(step_dea_limma() |> step_enrich(universe = "detected"))
#> Blueprint (root accepts exp)
#> └─ node_1  step_dea_limma() (contrast)
#>   └─ node_2  step_enrich(universe = "detected") (terminal)
blueprint(step_dea_ttest() |> step_enrich(
  method = "gsea", database = "KEGG",
  scope = "glycan_trait", by = "glycan_composition"
))
#> Blueprint (root accepts exp)
#> └─ node_1  step_dea_ttest() (contrast)
#>   └─ node_2  step_enrich(method = "gsea", database = "KEGG", scope = "glycan_trait", by = "glycan_composition") (terminal)
```
