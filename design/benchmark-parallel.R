# Run from the repository with the installed package and step dependencies.
# Rscript design/benchmark-parallel.R warm 2 3
# Rscript design/benchmark-parallel.R fresh 2 3 default impute2
# Rscript design/benchmark-parallel.R warm 4 3 impute4 impute8 contrasts
# Times are in seconds. The script prints results and never writes them to disk.
library(glysmith)

elapsed <- function() unname(proc.time()[["elapsed"]])

# Keep filter quosures separate from the big experiment bindings.
make_slices <- function() {
  blueprint(
    step_filter_col(NULL, group == "H"),
    step_filter_col(NULL, group == "C")
  )
}
two_groups <- function() {
  step_filter_col(
    NULL,
    group %in% c("H", "C"),
    .drop_levels = TRUE
  )
}
contrast <- function(groups) {
  step_filter_col(NULL, group %in% !!groups, .drop_levels = TRUE) |>
    step_dea_ttest()
}

make_cases <- function() {
  raw <- glyexp::real_experiment2
  proteins <- glyexp::real_experiment
  clean <- function(x) {
    z <- forge_analysis(x, blueprint(step_preprocess()))
    stopifnot(z$meta$nodes$node_1$status == "success")
    cast_exp(z)
  }
  delayedAssign("small", clean(raw))
  delayedAssign("large", clean(proteins))
  case <- function(x, bp) function() list(x = x, bp = bp)
  slices <- make_slices()
  omnibus <- blueprint(step_dea_anova(), step_dea_kruskal())
  methods <- blueprint(
    two_groups() |> fork(step_dea_ttest(), step_dea_wilcox())
  )
  mf <- function(i) step_impute(method = "miss_forest", seed = i)
  impute <- function(n) {
    branches <- lapply(122L + seq_len(n), mf)
    blueprint(step_remove() |> fork(!!!branches))
  }

  list(
    linear = case(small, blueprint(step_dea_limma() |> step_filter_sig_vars())),
    slice_small = case(raw, slices),
    slice_large = case(proteins, slices),
    thresholds = case(
      small,
      blueprint(
        step_dea_limma() |>
          fork(
            step_filter_sig_vars(p_adj_cutoff = 0.01),
            step_filter_sig_vars(),
            step_filter_sig_vars(p_adj_cutoff = 0.1)
          )
      )
    ),
    tests_small = case(small, methods),
    tests_large = case(large, methods),
    omnibus_small = case(small, omnibus),
    omnibus_large = case(large[seq_len(250), ], omnibus),
    plots = case(
      small,
      blueprint(step_pca(), step_heatmap(), step_correlation())
    ),
    nested = case(small, blueprint_default(preprocess = FALSE)),
    structures = case(
      small,
      blueprint(
        step_derive_traits(),
        step_quantify_dynamic_motifs(max_size = 2),
        step_quantify_branch_motifs()
      )
    ),
    default = case(raw, blueprint_default()),
    skew = case(
      raw,
      blueprint(
        step_remove() |>
          fork(mf(123L), step_impute(method = "min_prob", seed = 124L))
      )
    ),
    impute2 = case(raw, impute(2L)),
    impute4 = case(raw, impute(4L)),
    impute8 = case(raw, impute(8L)),
    contrasts = case(
      large,
      blueprint(
        contrast(c("H", "C")),
        contrast(c("M", "C")),
        contrast(c("Y", "C")),
        contrast(c("H", "M"))
      )
    )
  )
}

# Internal igraph identities can change between calls. Compare the IUPAC
# values and their directed graphs, including vertex and edge attributes.
check_table <- function(tbl) {
  for (name in names(tbl)) {
    graphs <- attr(tbl[[name]], "graphs", exact = TRUE)
    if (is.null(graphs)) {
      next
    }
    attr(tbl[[name]], "graphs") <- lapply(graphs, function(g) {
      list(
        directed = igraph::is_directed(g),
        attributes = igraph::graph_attr(g),
        data = igraph::as_data_frame(g, what = "both")
      )
    })
  }
  tbl
}

# Retain only the outputs needed for validation. Do not compare volatile
# plotting environments, timings or messages generated when packages load.
check_outputs <- function(z) {
  if (!all(vapply(z$meta$nodes, function(x) x$status == "success", TRUE))) {
    stop("A node did not succeed. Exclude this timing.")
  }
  if (
    any(startsWith(
      as.character(unlist(z$meta$reports)),
      "Report generation failed:"
    ))
  ) {
    stop("A report failed. Exclude this timing.")
  }
  outputs <- z$data[grepl("^node_[0-9]+$", names(z$data))]
  assays <- lapply(outputs, function(x) {
    if (inherits(x, "SummarizedExperiment")) {
      list(
        assay = SummarizedExperiment::assay(x),
        group = SummarizedExperiment::colData(x)[["group"]]
      )
    }
  })
  plots <- lapply(z$plots, function(p) {
    data <- if (inherits(p$plot, "ggplot")) p$plot$data
    list(
      type = class(p$plot),
      width = p$width,
      height = p$height,
      data = if (is.data.frame(data)) check_table(data)
    )
  })
  list(
    assays = assays,
    tables = lapply(z$tables, check_table),
    plots = plots,
    nodes = z$meta$nodes
  )
}

time_plan <- function(case, workers, pool = NULL) {
  n <- length(glysmith:::.compile_blueprint(case$bp)$nodes)
  begin <- end <- numeric(n)
  progress <- function(event) {
    if (event$status == "running") {
      begin[event$index] <<- elapsed() - start
    } else {
      end[event$index] <<- elapsed() - start
    }
  }
  set.seed(919)
  start <- elapsed()
  result <- if (is.null(pool)) {
    forge_analysis(case$x, case$bp, workers = workers, on_progress = progress)
  } else {
    forge_analysis(case$x, case$bp, pool = pool, on_progress = progress)
  }
  wall <- elapsed() - start
  list(
    total = wall,
    duration = end - begin,
    value = check_outputs(result)
  )
}

# Measure startup separately, outside all timed analyses. The main process
# can work during init, but has to wait for spawn and close.
measure_setup <- function(workers) {
  start <- elapsed()
  pool <- forge_pool(workers)
  launched <- elapsed()
  on.exit(close_pool(pool))
  glysmith:::.await_pool(pool)
  ready <- elapsed()
  close_pool(pool)
  c(
    spawn = launched - start,
    init = ready - launched,
    close = elapsed() - ready
  )
}

# Replay the ready queue in R/run-nodes.R. A new child has priority over
# previously ready siblings. Durations are predictions, in seconds.
schedule_time <- function(parents, ready, duration, workers) {
  finish <- rep(Inf, length(parents))
  time <- 0
  while (length(ready) || any(is.finite(finish))) {
    while (length(ready) && sum(is.finite(finish)) < workers) {
      i <- ready[[1L]]
      ready <- ready[-1L]
      finish[i] <- time + duration[i]
    }
    done <- which.min(finish)
    time <- finish[done]
    finish[done] <- Inf
    ready <- c(which(parents == done), ready)
  }
  time
}

# Prototype only. These are conservative trial settings, not benchmark
# results. Use just the first serial run to decide for subsequent pairs.
recommend <- function(parents, serial, workers, input_mb, has_plots, setup) {
  ready <- which(parents == 0L)
  prefix <- 0
  d <- serial$duration
  while (length(ready) == 1L) {
    prefix <- prefix + d[ready]
    ready <- which(parents == ready)
  }
  if (!length(ready) || has_plots) {
    return(1L)
  }

  cold <- !is.null(setup)
  cost <- if (cold) {
    setup[["spawn"]] + max(0, setup[["init"]] - prefix) + setup[["close"]]
  } else {
    0
  }
  work <- sum(d) - prefix
  path <- numeric(length(d))
  for (i in rev(seq_along(d))) {
    path[i] <- d[i] + max(0, path[parents == i])
  }
  span <- max(path[ready])
  threshold <- max(if (cold) 2 else 0.5, 0.15 * serial$total)
  if (work - max(span, work / workers) <= cost + threshold) {
    return(1L)
  }

  # Rough allowance for resource contention, dispatch, copying and first
  # package use. Input size is a proxy for the size of the wires.
  penalty <- 1.35 + 0.15 * (workers - 2)
  duration <- penalty * d + 0.02 + 0.025 * input_mb
  schedule <- schedule_time(parents, ready, duration, workers)
  saving <- work - schedule - cost - as.numeric(cold)
  if (saving > threshold) workers else 1L
}

replay <- function(runs, parents, workers, input_mb, has_plots, setup) {
  limit <- min(workers, sum(!seq_along(parents) %in% parents))
  k <- recommend(parents, runs[["1 1"]], limit, input_mb, has_plots, setup)
  ids <- seq_len(length(runs) / 2L)[-1L]
  times <- function(w) vapply(runs[paste(ids, w)], "[[", 0, "total")
  serial <- times(1L)
  parallel <- times(workers)
  selected <- if (k == 1L) serial else parallel
  cat("CHOOSE", k, "for", length(ids), "held-out runs\n")
  c(
    serial = sum(serial),
    parallel = sum(parallel),
    selected = sum(selected),
    best_per_pair = sum(pmin(serial, parallel)),
    chose_parallel = if (k > 1L) length(ids) else 0L,
    slower_than_serial = sum(selected > serial),
    regressions = sum(selected - serial > pmax(0.5, 0.05 * serial))
  )
}

run_benchmark <- function(mode, workers, repeats, cases = NULL) {
  stopifnot(mode %in% c("warm", "fresh"), workers >= 2L, repeats >= 1L)
  plans <- make_cases()
  if (is.null(cases)) {
    cases <- names(plans)
  }
  stopifnot(all(cases %in% names(plans)))
  pool <- NULL
  setups <- list()
  if (mode == "warm") {
    pool <- forge_pool(workers)
    on.exit(close_pool(pool), add = TRUE)
  }
  results <- list()
  totals <- list()
  for (name in cases) {
    plan <- plans[[name]]()
    nodes <- glysmith:::.compile_blueprint(plan$bp)$nodes
    parents <- match(
      vapply(nodes, "[[", "", "parent"),
      names(nodes),
      nomatch = 0L
    )
    limit <- min(workers, sum(!seq_along(parents) %in% parents))
    key <- as.character(limit)
    if (
      mode == "fresh" && repeats > 1L && limit > 1L && is.null(setups[[key]])
    ) {
      setups[[key]] <- measure_setup(limit)
      print(setups[[key]])
    }
    cat("PLAN", name, dim(plan$x), "parents", parents, format(Sys.time()), "\n")
    cat("CONCURRENCY", limit, "\n")
    # Prime main process and, for warm tests, run the actual branches once.
    ref <- time_plan(plan, 1L)$value
    run <- function(k, iteration) {
      z <- time_plan(plan, k, if (k > 1L) pool)
      comparison <- all.equal(ref, z$value)
      if (!isTRUE(comparison)) {
        stop("Different outputs for ", name, " — ", comparison[[1L]])
      }
      cat(
        "RUN",
        name,
        iteration,
        k,
        round(z$total, 4),
        "nodes",
        round(z$duration, 4),
        "\n"
      )
      z$value <- NULL
      z
    }
    if (mode == "warm") {
      run(workers, 0L)
    }
    runs <- list()
    for (i in seq_len(repeats)) {
      order <- if (i %% 2L == 1L) c(1L, workers) else c(workers, 1L)
      for (k in order) {
        runs[[paste(i, k)]] <- run(k, i)
      }
    }
    pair <- function(k) {
      vapply(runs[paste(seq_len(repeats), k)], "[[", 0, "total")
    }
    cat(
      "MEDIANS",
      name,
      "serial",
      median(pair(1L)),
      mode,
      workers,
      median(pair(workers)),
      "wins",
      if (limit > 1L) sum(pair(1L) > pair(workers)) else NA_integer_,
      "\n"
    )
    if (repeats > 1L && limit > 1L) {
      totals[[name]] <- replay(
        runs,
        parents,
        workers,
        length(serialize(plan$x, NULL)) / 1e6,
        length(ref$plots) > 0L,
        setups[[key]]
      )
    }
    results[[name]] <- runs
  }
  if (length(totals)) {
    print(Reduce(`+`, totals))
  }
  invisible(results)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) < 3L) {
    stop("Supply warm/fresh, worker count, repeats and optional case names.")
  }
  run_benchmark(
    args[1],
    as.integer(args[2]),
    as.integer(args[3]),
    if (length(args) > 3L) args[-(1:3)]
  )
}
