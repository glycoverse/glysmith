# Annotate the sequence surrounding each glycosylation site

Add `site_sequence` to rowData and the `site_sequences` table. Pass
local sequences or a FASTA path for offline use. With `fasta = NULL`,
the step queries UniProt at execution time. Sequence lookups bypass the
result cache.

## Usage

``` r
step_add_site_seq(.upstream = NULL, ..., fasta = NULL, n_aa = 7, taxid = 9606)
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

- fasta:

  Either a file path to a FASTA file, a named character vector with
  protein IDs as names and sequences as value, or `NULL` to fetch from
  UniProt. An empty character vector is an empty sequence snapshot (no
  lookup). Sequences are uppercased and whitespace is removed; missing
  or blank sequences are rejected before annotation and pipeline
  recording.

- n_aa:

  The number of amino acids to the left and right of the glycosylation
  site. For example, if `n_aa = 5`, the resulting sequence will contain
  11 amino acids.

- taxid:

  NCBI taxonomy ID for UniProt lookup. Default: `9606` (human).

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Examples

``` r
blueprint(step_add_site_seq(fasta = "proteins.fasta", n_aa = 5) |> step_logo(n_aa = 5))
#> Blueprint (root accepts exp)
#> └─ node_1  step_add_site_seq(fasta = "proteins.fasta", n_aa = 5) (exp)
#>   └─ node_2  step_logo(n_aa = 5) (terminal)
```
