# Refine generic glycan compositions

Select the highest-confidence compatible concrete composition using
[`glyanno::enhance_comp()`](https://glycoverse.github.io/glyanno/reference/enhance_comp.html).
Keep the original annotation where no candidate exists. The
`enhanced_compositions` table records each proposed change. Composition
matching does not use structural evidence.

## Usage

``` r
step_enhance_composition(
  .upstream = NULL,
  ...,
  glycan_type = NULL,
  species = NULL,
  mono_range = NULL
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

- glycan_type:

  Restrict candidates to this glycan type. Defaults to the experiment's
  glycan type when available.

- species:

  Species to select, matched without regard to letter case.

- mono_range:

  Named list of monosaccharide count ranges; see
  [`glydb::glydb_structures()`](https://glycoverse.github.io/glydb/reference/glydb_structures.html).

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Examples

``` r
blueprint(step_enhance_composition() |> step_infer_structure())
#> Blueprint (root accepts exp)
#> └─ node_1  step_enhance_composition() (exp)
#>   └─ node_2  step_infer_structure() (exp)
```
