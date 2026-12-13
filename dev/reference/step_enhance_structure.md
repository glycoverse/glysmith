# Refine glycan structures with database candidates

Select the highest-confidence compatible structure with
[`glyanno::enhance_struc()`](https://glycoverse.github.io/glyanno/reference/enhance_struc.html).
The `enhanced_structures` table records the original annotation,
candidate and match status. Keep unmatched rows and their original
annotations. Treat enhanced structures as inferences.

## Usage

``` r
step_enhance_structure(
  .upstream = NULL,
  ...,
  glycan_type = NULL,
  species = NULL,
  structure_level = "intact",
  mono_type = "concrete",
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

- structure_level:

  Structure resolution, `"intact"` (default) or `"topological"`.

- mono_type:

  Monosaccharide resolution, `"concrete"` (default) or `"generic"`.

- mono_range:

  Named list of monosaccharide count ranges; see
  [`glydb::glydb_structures()`](https://glycoverse.github.io/glydb/reference/glydb_structures.html).

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Examples

``` r
blueprint(step_enhance_structure(species = "Homo sapiens"))
#> Blueprint (root accepts exp)
#> └─ node_1  step_enhance_structure(species = "Homo sapiens") (exp)
```
