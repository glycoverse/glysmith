# Default group-comparison blueprint

Preprocess the input once, then run limma and PCA on separate branches.
The limma branch produces a volcano plot and a heatmap of features
retained by significance filtering. Limma chooses its default contrasts
from the observed groups. Enrichment and derived trait analysis are
opt-in.

## Usage

``` r
blueprint_default(preprocess = TRUE, enrich = FALSE, traits = FALSE)
```

## Arguments

- preprocess:

  Whether to include
  [`step_preprocess()`](https://glycoverse.github.io/glysmith/dev/reference/step_preprocess.md).

- enrich:

  Whether to include the enrichment steps, i.e.
  [`step_sig_enrich_go()`](https://glycoverse.github.io/glysmith/dev/reference/step_sig_enrich_go.md),
  [`step_sig_enrich_kegg()`](https://glycoverse.github.io/glysmith/dev/reference/step_sig_enrich_kegg.md),
  and
  [`step_sig_enrich_reactome()`](https://glycoverse.github.io/glysmith/dev/reference/step_sig_enrich_reactome.md).

- traits:

  Whether to include the derived trait analysis steps, including
  [`step_derive_traits()`](https://glycoverse.github.io/glysmith/dev/reference/step_derive_traits.md)
  and
  [`step_dea_limma()`](https://glycoverse.github.io/glysmith/dev/reference/step_dea_limma.md).

## Value

A `glysmith_blueprint` object.

## Examples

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
