# Impute missing abundances

Use
[`glyclean::auto_impute()`](https://glycoverse.github.io/glyclean/reference/auto_impute.html)
or select an `impute_*` function by its suffix. Automatic imputation
uses the full sample set. For grouped imputation, select a method that
accepts `by`.

## Usage

``` r
step_impute(
  .upstream = NULL,
  ...,
  method = c("auto", "zero", "sample_min", "half_sample_min", "sw_knn", "fw_knn", "bpca",
    "ppca", "svd", "min_prob", "miss_forest", "dreamai"),
  by = NULL,
  k = 5,
  q = 0.01,
  tune.sigma = 1,
  seed = 123,
  dreamai_methods = NULL,
  ntree = NULL,
  iter_SpectroFM = NULL,
  gamma_ADMIN = NULL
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

  Imputation method. `"auto"` selects by experiment type and sample
  count. Explicit methods are `"zero"`, `"sample_min"`,
  `"half_sample_min"`, `"sw_knn"`, `"fw_knn"`, `"bpca"`, `"ppca"`,
  `"svd"`, `"min_prob"`, `"miss_forest"` and `"dreamai"`.

- by:

  Grouping column or vector for nearest-neighbor, PCA, SVD, MinProb,
  missForest and DreamAI imputation.

- k:

  Number of neighbors for `sw_knn` and `fw_knn` (default 5), or DreamAI
  (default 10 when omitted).

- q:

  Lower quantile for `min_prob`.

- tune.sigma:

  Scale factor for the standard deviation in `min_prob`.

- seed:

  Random seed for automatic, nearest-neighbor, PCA, SVD, MinProb,
  missForest and DreamAI imputation.

- dreamai_methods:

  Components for
  [`glyclean::impute_dreamai()`](https://glycoverse.github.io/glyclean/reference/impute_dreamai.html).
  Choose from `"KNN"`, `"MissForest"`, `"ADMIN"`, `"Birnn"`,
  `"SpectroFM"` and `"RegImpute"`. The default uses all six. DreamAI
  must already be installed.

- ntree, iter_SpectroFM, gamma_ADMIN:

  Optional DreamAI tuning parameters for MissForest, SpectroFM and
  ADMIN, respectively.

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Examples

``` r
step_impute(method = "half_sample_min")
#> <step "step_impute(method = \"half_sample_min\")"> Impute missing abundances
#> (half_sample_min)
step_impute(method = "min_prob", by = "group", q = 0.02, seed = 42)
#> <step "step_impute(method = \"min_prob\", by = \"group\", q = 0.02, seed =
#> 42)"> Impute missing abundances (min_prob)
```
