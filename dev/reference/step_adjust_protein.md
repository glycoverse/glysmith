# Step: Adjust Protein Abundance

Adjust glycoform quantification values by correcting for protein
abundance utilizing
[`glyclean::adjust_protein()`](https://glycoverse.github.io/glyclean/reference/adjust_protein.html).
Usually this step should be run after
[`step_preprocess()`](https://glycoverse.github.io/glysmith/dev/reference/step_preprocess.md).

This step requires `exp` (experiment data).

## Usage

``` r
step_adjust_protein(
  .upstream = NULL,
  ...,
  pro_expr_path = NULL,
  method = "ratio",
  pro_scale = "raw"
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

- pro_expr_path:

  Path to the protein expression matrix file. If `NULL`, this step will
  be skipped. Can be:

  - A CSV/TSV file with the first column as protein accessions and
    remaining columns as sample names.

  - An RDS file with a matrix or data.frame with row names as protein
    accessions and columns as sample names.

- method:

  The method to use for protein adjustment. Either "ratio" or "reg".
  Default is "ratio".

- pro_scale:

  Representation of the protein matrix: `"raw"` (default), `"log"`
  (natural logarithm), `"log2"`, or `"log10"`. This is independent of
  the experiment scale. Supply the scale actually stored in the file; no
  scale is inferred. Ordinary logarithms are supported, not log(x + 1).
  The adjusted experiment retains its original scale. `"logx"` and
  unknown scales are rejected because they cannot be decoded
  unambiguously.

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Details

Data required:

- `exp`: The experiment to adjust

Data generated:

- `unadj_exp`: The original experiment (previous `exp`, saved for
  reference)

This step is special in that it silently overwrites the `exp` data with
the adjusted experiment. This ensures that no matter if adjustment is
performed or not, the "active" experiment is always under the key `exp`.
The previous `exp` is saved as `unadj_exp` for reference.

## See also

[`glyclean::adjust_protein()`](https://glycoverse.github.io/glyclean/reference/adjust_protein.html)

## Examples

``` r
fake_pro_expr_mat <- matrix(rnorm(100), nrow = 10, ncol = 10)
rownames(fake_pro_expr_mat) <- paste0("P", seq_len(10))
colnames(fake_pro_expr_mat) <- paste0("S", seq_len(10))
fake_pro_expr_path <- tempfile(fileext = ".rds")
saveRDS(fake_pro_expr_mat, fake_pro_expr_path)
step_adjust_protein(pro_expr_path = fake_pro_expr_path)
#> <step "step_adjust_protein(pro_expr_path = fake_pro_expr_path)"> Protein
#> adjustment
```
