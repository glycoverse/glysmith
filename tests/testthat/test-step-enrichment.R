# ----- step_sig_enrich -----
run_sig_enrich_step <- function(step_fun, kind) {
  skip_if_not_installed("glyfun")
  skip_if_not_installed("enrichplot")

  suppressMessages(
    exp <- glyexp::real_experiment |>
      glyexp::filter_col(group %in% c("H", "C")) |>
      glyexp::mutate_col(group = factor(group)) |>
      glyexp::slice_head_row(20) |>
      glyclean::auto_clean()
  )

  ctx <- new_ctx(exp, "group")
  dea_res <- structure(
    list(
      tidy_result = tibble::tibble(
        protein = "P12345",
        log2fc = 2,
        p_adj = 0.001
      ),
      meta_data = list()
    ),
    class = c("glystats_ttest_res", "glystats_res")
  )
  ctx <- ctx_add_data(ctx, "dea_res", dea_res)

  mock_tbl <- tibble::tibble(
    description = c("term_a", "term_b"),
    p_adj = c(0.01, 0.2)
  )
  called <- new.env(parent = emptyenv())
  mock_enrich <- function(dea_res, ...) {
    called$dea_res <- dea_res
    called$args <- list(...)
    structure(mock_tbl, class = c("mock_enrich", class(mock_tbl)))
  }
  local_mocked_bindings(
    detected_universe = function(x) {
      called$detected_universe_input <- x
      "P12345"
    },
    enrich_glyco = mock_enrich,
    .package = "glyfun"
  )
  local_mocked_bindings(
    dotplot = function(...) ggplot2::ggplot(),
    .package = "enrichplot"
  )

  step_obj <- step_fun()
  expect_equal(step_obj$connected$accepts, c("contrast", "omnibus"))
  expect_true(step_obj$condition(ctx)$check)
  ctx <- step_obj$run(ctx)
  expect_identical(called$dea_res, dea_res)
  expect_identical(called$args$method, "ora")
  expect_identical(called$args$scope, "protein")
  expect_identical(.enrich_keys[[called$args$database]], kind)
  expect_true(kind %in% names(ctx$tables))
  expect_true(kind %in% names(ctx$plots))
  invisible(called)
}

test_that("step_sig_enrich_go generates results", {
  run_sig_enrich_step(step_sig_enrich_go, "go")
})

test_that("step_sig_enrich_kegg generates results", {
  run_sig_enrich_step(step_sig_enrich_kegg, "kegg")
})

test_that("step_sig_enrich_reactome generates results", {
  run_sig_enrich_step(step_sig_enrich_reactome, "reactome")
})

test_that("step_sig_enrich_ncg generates results", {
  run_sig_enrich_step(step_sig_enrich_ncg, "ncg")
})

test_that("step_sig_enrich_wp generates results", {
  run_sig_enrich_step(step_sig_enrich_wp, "wp")
})

test_that("step_sig_enrich_do generates results", {
  run_sig_enrich_step(step_sig_enrich_do, "do")
})

test_that("step_sig_enrich passes detected proteins as universe", {
  called <- run_sig_enrich_step(
    function() step_sig_enrich_go(universe = "detected"),
    "go"
  )

  expect_type(called$args$universe, "character")
  expect_s4_class(called$detected_universe_input, "GlycoproteomicSE")
})

test_that("database shortcuts and the unified step dispatch both scopes and methods", {
  skip_if_not_installed("glyfun", "0.3.0")
  skip_if_not_installed("glystats")
  ctx <- suppressMessages(step_dea_ttest()$run(new_ctx(
    step_fixture(),
    "group"
  )))
  seen <- NULL
  local_mocked_bindings(
    enrich_glyco = function(fit, ...) {
      seen <<- list(...)
      data.frame(
        Description = c("Catalysis", "Binding"),
        Cluster = c("A", "B"),
        NES = c(-1, 1.5),
        p.adjust = c(0.15, 0.03),
        pvalue = c(0.04, 0.01)
      )
    },
    .package = "glyfun"
  )
  for (db in names(.enrich_keys)) {
    for (method in c("ora", "gsea")) {
      for (scope in c("protein", "glycan_trait")) {
        by <- if (scope == "glycan_trait") "glycan_composition"
        suffix <- .enrich_keys[[db]]
        prefix <- if (method == "ora") "sig_enrich_" else "gsea_"
        shortcut <- get(paste0("step_", prefix, suffix))
        unified <- step_enrich(
          database = db,
          method = method,
          scope = scope,
          by = by,
          plot_type = "none"
        )
        for (node in list(
          unified,
          shortcut(scope = scope, by = by, plot_type = "none")
        )) {
          expect_true(node$condition(ctx)$check)
          out <- node$run(ctx)
          expect_identical(
            list(seen$database, seen$method, seen$scope, seen$by),
            list(db, method, scope, by)
          )
          key <- if (node$id == "enrich" || method == "gsea") {
            paste(method, suffix, sep = "_")
          } else {
            suffix
          }
          expect_named(out$tables, c("dea", key))
          expect_equal(out$tables[[key]]$p_adj, c(0.15, 0.03))
          expect_equal(out$tables[[key]]$NES, c(-1, 1.5))
          expect_match(node$report(out), "B / Binding")
          expect_no_match(node$report(out), "Catalysis")
          expect_length(out$plots, 0L)
          expect_false("enrichplot" %in% node$packages)
          expect_null(.cache_key(node, list(key = "fit")))
        }
      }
    }
  }
})

test_that("GSEA uses the full fit and ORA handles an empty set of terms", {
  skip_if_not_installed("glyfun", "0.3.0")
  skip_if_not_installed("glystats")
  calls <- list()
  local_mocked_bindings(
    enrich_glyco = function(fit, ...) {
      calls[[length(calls) + 1L]] <<- c(list(fit = fit), list(...))
      NULL
    },
    .package = "glyfun"
  )
  bp <- blueprint(
    step_dea_ttest() |>
      fork(
        step_enrich(
          database = "KEGG",
          universe = "detected",
          plot_type = "none"
        ),
        step_gsea_kegg(
          rank_by = "log2fc",
          aggr = "max",
          seed = TRUE,
          plot_type = "none"
        )
      )
  )
  skip_if_glysmith_deps_not_installed(bp)
  x <- step_fixture()
  r <- suppressMessages(forge_analysis(x, bp))
  expect_nodes_ok(r)
  expect_identical(calls[[1]]$fit, calls[[2]]$fit)
  expect_equal(nrow(calls[[2]]$fit$tidy_result), nrow(x))
  expect_equal(calls[[1]]$universe, SummarizedExperiment::rowData(x)$protein)
  expect_false("universe" %in% names(calls[[2]]))
  expect_true(calls[[2]]$seed)
  expect_identical(calls[[2]]$rank_by, "log2fc")
  expect_identical(calls[[2]]$aggr, "max")
  expect_equal(nrow(cast_table(r, "node_2__ora_kegg")), 0L)
  expect_equal(nrow(cast_table(r, "node_3__gsea_kegg")), 0L)
  expect_length(r$plots, 0L)
})

test_that("incompatible enrichment configurations fail before execution", {
  expect_error(step_enrich(method = "gsea", universe = "all"), "universe")
  expect_error(step_enrich(method = "gsea", dea_p_cutoff = 1), "dea_p_cutoff")
  expect_error(step_enrich(rank_by = "log2fc"), "rank_by")
  expect_error(step_enrich(database = "KEGG", ont = "MF"), "ont")
  expect_error(step_gsea_do(by = "motif"), "glycan_trait")
  expect_error(step_sig_enrich_go(scope = "glycan_trait", by = ""), "by")
  expect_error(step_gsea_kegg(rank_by = "p_adj"), "log10p")
  expect_error(step_gsea_go(min_gs_size = 15, max_gs_size = 1))
  expect_error(step_enrich(plot_type = "map"), "plot_type")
  expect_true("DOSE" %in% step_gsea_do()$packages)
  expect_true("ReactomePA" %in% step_enrich(database = "Reactome")$packages)
  expect_true(
    "org.Mm.eg.db" %in% step_sig_enrich_go(orgdb = "org.Mm.eg.db")$packages
  )
})

test_that("only p-value GSEA can consume log-ratio contrasts", {
  skip_if_not_installed("glystats")
  ctx <- suppressMessages(step_dea_ttest()$run(new_ctx(
    step_fixture(),
    "group"
  )))
  ctx$data$dea_res$preprocessing$input_scale <- "logx"
  expect_false(step_enrich()$condition(ctx)$check)
  expect_false(step_gsea_go()$condition(ctx)$check)
  expect_true(step_gsea_go(rank_by = "log10p")$condition(ctx)$check)
  expect_true(
    step_enrich(method = "gsea", rank_by = "log10p")$condition(ctx)$check
  )
  ctx$data$exp <- glyexp::real_experiment2
  expect_false(step_gsea_go(rank_by = "log10p")$condition(ctx)$check)
})

test_that("trait and ranked barplots preserve direction and group labels", {
  tbl <- tibble::tibble(
    Cluster = c("A", "B"),
    description = "Binding",
    NES = c(-1.3, 1.2),
    p_adj = c(0.02, 0.01)
  )
  p <- .plot_glyfun_enrich(NULL, tbl, "barplot")
  expect_equal(p$data$value, c(1.2, -1.3))
  expect_equal(as.character(p$data$term), c("B / Binding", "A / Binding"))
  expect_silent(ggplot2::ggplot_build(p))
})

test_that("enrichment skips fits lacking required effects, p-values or protein annotations", {
  skip_if_not_installed("glystats")
  skip_if_not_installed("limma")
  ctx <- new_ctx(step_fixture(), "group")
  raw <- suppressMessages(step_dea_limma(log_transform = FALSE)$run(ctx))
  expect_false(step_sig_enrich_go()$condition(raw)$check)
  expect_false(step_enrich(method = "gsea")$condition(raw)$check)
  expect_true(step_gsea_go(rank_by = "log10p")$condition(raw)$check)
  unadjusted <- suppressMessages(step_dea_ttest(p_adj_method = NULL)$run(ctx))
  expect_silent(check <- step_enrich()$condition(unadjusted))
  expect_false(check$check)
  expect_true(step_gsea_go()$condition(unadjusted)$check)
  bare <- suppressMessages(step_dea_ttest(add_info = FALSE)$run(ctx))
  expect_false(step_gsea_go()$condition(bare)$check)
})
