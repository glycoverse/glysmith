# Step: Plot QC

Generate quality control plots for the experiment using `glyclean`
plotting functions. This step can be used before AND after
[`step_preprocess()`](https://glycoverse.github.io/glysmith/dev/reference/step_preprocess.md)
to generate QC plots at different stages.

This step requires `exp` (experiment data).

## Usage

``` r
step_plot_qc(
  .upstream = NULL,
  ...,
  when = "post",
  batch_col = "batch",
  rep_col = NULL,
  plot_width = 7,
  plot_height = 5,
  method = NULL,
  on = "sample",
  by = NULL,
  n_pairs = 9,
  seed = 123,
  show_colnames = TRUE,
  fontsize_col = 10,
  angle_col = "270",
  border_color = "grey60",
  legend = TRUE,
  main = NA_character_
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

- when:

  Character string indicating when this QC step is run. Use `"pre"` for
  pre-preprocessing QC, `"post"` for post-preprocessing QC, or
  `"generic"` (also `NULL`) for generic QC. This is appended to the step
  ID. Default is `"post"`.

- batch_col:

  Column name for batch information (for
  [`glyclean::plot_batch_pca()`](https://glycoverse.github.io/glyclean/reference/plot_batch_pca.html)).

- rep_col:

  Column name for replicate information (for
  [`glyclean::plot_rep_scatter()`](https://glycoverse.github.io/glyclean/reference/plot_rep_scatter.html)).

- plot_width:

  Width of plots in inches. Default is 7.

- plot_height:

  Height of plots in inches. Default is 5.

- method:

  A single QC plot to generate at any stage. Choose `"missing_heatmap"`,
  `"missing_bar"`, `"tic_bar"`, `"rank_abundance"`, `"int_boxplot"`,
  `"rle"`, `"cv_dent"`, `"batch_pca"` or `"rep_scatter"`.

- on:

  Axis for a single missingness bar plot (sample or variable).

- by:

  Grouping column or vector for a single intensity boxplot, RLE or CV
  density plot.

- n_pairs:

  Number of pairs for a replicate scatter plot.

- seed:

  Random seed for choosing replicate pairs.

- show_colnames, fontsize_col, angle_col, border_color, legend, main:

  Extra
  [`pheatmap::pheatmap()`](https://rdrr.io/pkg/pheatmap/man/pheatmap.html)
  controls for `method = "missing_heatmap"`. In a pre-processing panel
  these affect only the missingness heatmap.

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Details

Data required:

- `exp`: The experiment to plot QC for

The default panel (`method = NULL`) generates the following plots.

- `qc_missing_heatmap`: Missing value heatmap

- `qc_missing_samples_bar`: Missing value bar plot on samples

- `qc_missing_variables_bar`: Missing value bar plot on variables

- `qc_tic_bar`: Total intensity count bar plot

- `qc_rank_abundance`: Rank abundance plot

- `qc_int_boxplot`: Intensity boxplot

- `qc_rle`: RLE plot

- `qc_cv_dent`: CV density plot

- `qc_batch_pca`: PCA score plot colored by batch (if `batch_col`
  provided)

- `qc_rep_scatter`: Replicate scatter plots (if `rep_col` provided)

When `when = "pre"`, plots are prefixed with `qc_pre_` to distinguish
from post-QC plots. When `when = "post"` or `NULL`, plots use the
standard `qc_` prefix.

## See also

[`glyclean::plot_missing_heatmap()`](https://glycoverse.github.io/glyclean/reference/plot_missing_heatmap.html),
[`glyclean::plot_tic_bar()`](https://glycoverse.github.io/glyclean/reference/plot_tic_bar.html),
and other glyclean plotting functions.

## Examples

``` r
step_plot_qc(when = "pre")
#> <step "step_plot_qc(when = \"pre\")"> QC (pre-preprocessing)
step_plot_qc(when = "post")
#> <step "step_plot_qc(when = \"post\")"> QC (post-preprocessing)
step_plot_qc(when = "post", method = "missing_bar", on = "variable")
#> <step "step_plot_qc(when = \"post\", method = \"missing_bar\", on =
#> \"variable\")"> QC (post-preprocessing) missing_bar
```
