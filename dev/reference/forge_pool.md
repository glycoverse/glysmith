# Reuse local R workers across analyses

Start a pool once and pass it to successive
[`forge_analysis()`](https://glycoverse.github.io/glysmith/dev/reference/forge_analysis.md)
calls. This saves startup time when comparing blueprints or rerunning an
analysis with different settings. Each call computes its own results
unless you also pass a
[`forge_cache()`](https://glycoverse.github.io/glysmith/dev/reference/forge_cache.md)
to reuse unchanged steps. Pass both `pool` and `workers = "auto"` to
[`forge_analysis()`](https://glycoverse.github.io/glysmith/dev/reference/forge_analysis.md)
to let glysmith choose how many of the available workers to use for each
call.

## Usage

``` r
forge_pool(workers = 2L)

close_pool(pool)
```

## Arguments

- workers:

  Number of local R workers to start. Supply an integer of at least two.
  Requires the optional package `mirai` (\>= 2.6.0).

- pool:

  A pool returned by `forge_pool()`.

## Value

`forge_pool()` returns a `glysmith_pool` object. `close_pool()` stops
its workers and returns `NULL` invisibly.

## Details

Workers load glysmith and glyexp in the background. The first analysis
waits for initialization at its first split. Other packages load as
needed. Workers consume memory until you close the pool.

Use a pool for one analysis at a time in the R session that created it.
Calling `close_pool()` twice is safe. Inside a function, use
`on.exit(close_pool(pool), add = TRUE)` to release workers even on
error.

## Examples

``` r
if (FALSE) { # \dontrun{
pool <- forge_pool(2)
tryCatch({
  exp <- glyexp::real_experiment2
  a <- forge_analysis(exp, blueprint_default(), pool = pool)
  b <- forge_analysis(exp, blueprint_default(traits = TRUE), pool = pool)
}, finally = close_pool(pool))
} # }
```
