# Calculate enzyme product-to-substrate abundance ratios

Use
[`glyenzy::product_substrate_ratio()`](https://glycoverse.github.io/glyenzy/reference/product_substrate_ratio.html)
for the whole glycome or separately at every glycosite in
glycoproteomics. Returns a SummarizedExperiment and a long table named
`product_substrate_ratio`. Zero substrate sums yield NA. These ratios
are abundance proxies. They do not measure enzyme activity or flux.

## Usage

``` r
step_product_substrate_ratio(.upstream = NULL, ..., enzymes = NULL)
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

- enzymes:

  A character vector of concrete gene symbols or abstract activity names
  for glycosyltransferases or sulfotransferases, or a list of their
  [`enzyme()`](https://glycoverse.github.io/glyenzy/reference/enzyme.html)
  objects. Concrete and abstract enzymes cannot be mixed. Starter
  glycosyltransferases are not supported because their substrates are
  not glycans.

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Examples

``` r
blueprint(step_product_substrate_ratio(enzymes = c("FUT8", "ST6GAL1")) |>
  step_dea_limma())
#> Blueprint (root accepts exp)
#> └─ node_1  step_product_substrate_ratio(enzymes = c("FUT8", "ST6GAL1")) (exp)
#>   └─ node_2  step_dea_limma() (contrast)
```
