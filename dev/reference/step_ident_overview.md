# Step: Identification Overview

Summarize the experiment using
[`glyexp::summarize_experiment()`](https://glycoverse.github.io/glyexp/reference/summarize_experiment.html).
This is usually the first step, BEFORE
[`step_preprocess()`](https://glycoverse.github.io/glysmith/dev/reference/step_preprocess.md).
Very light-weight to run, so always include it.

This step requires `exp` (experiment data).

## Usage

``` r
step_ident_overview(.upstream = NULL, ..., count_struct = NULL)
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

- count_struct:

  For counting glycopeptides and glycoforms. whether to count the number
  of glycan structures or glycopeptides. If `TRUE`, glycopeptides or
  glycoforms bearing different glycan structures with the same glycan
  composition are counted as different ones. If not provided (NULL),
  defaults to `TRUE` if `glycan_structure` column exists in the variable
  information tibble, otherwise `FALSE`.

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Details

Data required:

- `exp`: The experiment to summarize

Tables generated:

- `summary`: A table containing the identification overview of the
  experiment

## See also

[`glyexp::summarize_experiment()`](https://glycoverse.github.io/glyexp/reference/summarize_experiment.html)

## Examples

``` r
step_ident_overview()
#> <step "step_ident_overview()"> Identification overview
```
