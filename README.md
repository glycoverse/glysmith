
<!-- README.md is generated from README.Rmd. Please edit that file -->

# glysmith <a href="https://glycoverse.github.io/glysmith/"><img src="man/figures/logo.png" align="right" height="138" /></a>

<!-- badges: start -->

[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![R-universe
version](https://glycoverse.r-universe.dev/glysmith/badges/version)](https://glycoverse.r-universe.dev/glysmith)
[![R-CMD-check](https://github.com/glycoverse/glysmith/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/glycoverse/glysmith/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/glycoverse/glysmith/graph/badge.svg)](https://app.codecov.io/gh/glycoverse/glysmith)
<!-- badges: end -->

> **One Ring to rule them all.** — *The Lord of the Rings*

<img src="man/figures/ring.png" style="width:25.0%" />

Be overwhelmed by the complexity of glycoverse?

Imagine a package, performing all analysis you need, PCA, DEA,
enrichment, or even advanced glycan derived trait analysis, in just one
line of code.

Try glysmith! Perform the comprehensive analysis pipeline with one
function call.

<https://github.com/user-attachments/assets/d1eede5f-f919-428b-a5e8-574a8ab6f863>

## Installation

### Docker (recommended)

glysmith needs a lot of dependencies, so the best way to use it is
through [Docker](https://www.docker.com/products/cli/).

The Docker image includes R, glysmith, its optional analysis
dependencies, the core Glycoverse packages, and Pandoc for HTML reports.
It is available on both [Docker
Hub](https://hub.docker.com/r/fubin1999/glysmith) and [GitHub Container
Registry](https://github.com/glycoverse/glysmith/pkgs/container/glysmith).

Run these commands from your analysis directory to start an interactive
R session. Remember to replace `/workspace` with your own analysis
directory.

``` sh
docker run --rm -it \
  --mount "type=bind,source=$(pwd),target=/workspace" \
  fubin1999/glysmith:latest
```

At the R prompt, run `library(glysmith)`, then start using glysmith
interactively. The result files will be saved to `/workspace` or your
analysis directory.

For Linux file permissions, versioned tags, verification, and local
builds, see the [Docker
guide](https://github.com/glycoverse/glysmith/blob/main/docker/README.md).

### Install in R

You can also use glysmith in an existing R environment, by installing it
as a normal R package. Install the latest release from
[r-universe](https://glycoverse.r-universe.dev/glysmith) with `pak`.

``` r
# install.packages("pak")
pak::repo_add(glycoverse = "https://glycoverse.r-universe.dev")
pak::pkg_install("glysmith")
```

After installation, check the packages required by the default analysis
blueprint.

``` r
glysmith::check_glysmith_deps()
```

For troubleshooting, see the [glycoverse installation
guide](https://github.com/glycoverse/glycoverse#installation).

## Example

``` r
library(glyread)
library(glysmith)

exp <- read_pglyco3("pglyco3_result.txt", sample_info = "sample_info.csv")

# One line of code for the comprehensive analysis pipeline
result <- forge_analysis(exp)

# One line of code to save the results
quench_result(result, "path/to/save")

# One line of code to generate a report
polish_report(result, "report.html", open = FALSE)
```

After running the above `quench_result` line, you will get an organized
result folder:

![](man/figures/result-folder.png)

Open `report.html` from your analysis directory in your browser.

![](man/figures/report.png)

*The report shown above was generated with `use_ai = TRUE`.*

To run a custom analysis, pass a blueprint to `forge_analysis()`. Here a
single limma fit supplies a volcano plot, a bubble plot and a filter for
the heatmap. Use exact argument names for analysis options, such as
`show_rownames`.

``` r
bp <- blueprint(
  step_preprocess() |>
  step_dea_limma() |>
  fork(
    step_volcano(),
    step_bubble(),
    step_filter_sig_vars() |> step_heatmap(show_rownames = TRUE)
  )
)
result <- forge_analysis(exp, blueprint = bp)
```

With annotated glycan structures, you can build one biosynthesis network
across the whole experiment. The graph includes shared intermediates.
The feature table maps each input row to its target node.

``` r
bp <- blueprint(step_biosynthesis_network())
network <- forge_analysis(glyexp::real_experiment2, bp)
graph <- cast_data(network, "node_1__biosynthesis_network")
features <- cast_table(network, "node_1__biosynthesis_features")
```

See the [blueprint
guide](https://glycoverse.github.io/glysmith/articles/blueprint.html)
for model selection, clustering and enrichment by glycan trait.
