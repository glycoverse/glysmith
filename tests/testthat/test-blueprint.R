test_that("saved trees round-trip and flat RDS plans are rejected", {
  bp <- blueprint(step_dea_limma() |> step_volcano())
  path <- withr::local_tempfile()
  write_blueprint(bp, path)
  expect_equal(read_blueprint(path), bp)
  old <- structure(list(step_pca()), class = "glysmith_blueprint")
  saveRDS(old, path)
  expect_error(read_blueprint(path), "Incompatible blueprint")
  expect_error(
    forge_analysis(glyexp::real_experiment2, old),
    "Incompatible blueprint"
  )
})

test_that("independent entries use the external experiment and serial steps use their producer", {
  parallel <- blueprint(
    first = step_zero_to_na(),
    second = step_pca(),
  )
  nodes <- .compile_blueprint(parallel)$nodes
  expect_identical(
    vapply(nodes, "[[", "", "parent") |> unname(),
    c("root", "root")
  )
  expect_identical(
    vapply(nodes, "[[", "", "route") |> unname(),
    c("first", "second")
  )
  expect_identical(.compile_blueprint(parallel)$main_exp, "root")

  serial <- blueprint(step_zero_to_na() |> step_pca())
  expect_identical(.compile_blueprint(serial)$nodes$node_2$parent, "node_1")
  expect_identical(.compile_blueprint(serial)$main_exp, "node_1")
  expect_error(blueprint(), "at least one")
  expect_no_error(blueprint(step_pca()))
  expect_error(blueprint(step_pca(), , step_heatmap()), "empty")
  expect_error(blueprint(step_volcano()), "requires.*contrast")
  expect_error(fork(step_zero_to_na(), , step_heatmap()), "empty")
  expect_error(fork(step_zero_to_na()), "one or more")
  expect_error(
    br(NULL, name = "side", route = step_zero_to_na(), step_pca()),
    "unused argument"
  )
  expect_error(step_heatmap(parallel), "terminal step or fork")
  expect_error(step_pca(42), "route|upstream")
})

test_that("pipes and nested calls bind the first argument as upstream", {
  piped <- blueprint(
    step_zero_to_na() |>
      fork(
        step_pca(),
        subgroup = step_filter_col(
          NULL,
          group %in% c("A", "B"),
          .drop_levels = TRUE
        ) |>
          step_heatmap()
      )
  )
  nested <- blueprint(fork(
    step_zero_to_na(),
    step_pca(),
    subgroup = step_heatmap(step_filter_col(
      NULL,
      group %in% c("A", "B"),
      .drop_levels = TRUE
    ))
  ))
  for (bp in list(piped, nested)) {
    nodes <- .compile_blueprint(bp)$nodes
    expect_identical(
      unname(vapply(nodes, "[[", "", "parent")),
      c("root", "node_1", "node_1", "node_3")
    )
    expect_identical(
      unname(vapply(nodes, "[[", "", "route")),
      c("", "", "subgroup", "subgroup")
    )
  }
  expect_identical(capture.output(print(nested)), capture.output(print(piped)))
})

test_that("open branching fragments attach to the shared inlet", {
  side <- br(NULL, name = "overview", route = step_ident_overview()) |>
    step_pca()
  branches <- fork(NULL, side, step_heatmap())
  nested <- blueprint(step_zero_to_na() |> fork(scores = branches))
  nodes <- .compile_blueprint(nested)$nodes
  expect_identical(
    unname(vapply(nodes, "[[", "", "parent")),
    c("root", "node_1", "node_1", "node_1")
  )
  expect_identical(
    unname(vapply(nodes, "[[", "", "route")),
    c("", "scores/overview", "scores", "scores")
  )
  expect_error(blueprint(branches), "blueprint")
  expect_error(fork(first = step_pca(), second = step_heatmap()), "upstream")
  expect_error(nested |> step_pca(), "terminal step or fork")
})

test_that("every public analysis step reserves its first argument for routing", {
  constructors <- grep("^step_", getNamespaceExports("glysmith"), value = TRUE)
  expect_false("step_start" %in% constructors)
  for (name in constructors) {
    constructor <- getExportedValue("glysmith", name)
    expect_identical(names(formals(constructor))[1L], ".upstream", label = name)
    expect_null(formals(constructor)$.upstream)
  }
})

test_that("saved blueprints with earlier format versions are rejected", {
  old <- structure(
    list(step_pca(), step_heatmap()),
    class = "glysmith_blueprint"
  )
  file <- withr::local_tempfile()
  for (version in c(2L, 3L)) {
    attr(old, "format_version") <- version
    saveRDS(old, file)
    expect_error(read_blueprint(file), "Incompatible blueprint")
    expect_error(
      blueprint(step_preprocess() |> fork(old)),
      "Incompatible blueprint"
    )
  }
})

test_that("tree colors distinguish steps, routes and output types without changing the text", {
  bp <- blueprint(
    br(NULL, name = "scores", route = step_pca()) |>
      step_dea_limma() |>
      step_filter_sig_vars()
  )
  withr::local_options(list(cli.num_colors = 1L))
  plain <- capture.output(print(bp))
  expect_false(any(cli::ansi_has_any(plain)))

  withr::local_options(list(cli.num_colors = 256L))
  colored <- capture.output(print(bp))
  expect_identical(as.character(cli::ansi_strip(colored)), plain)
  expect_true(any(cli::ansi_has_any(colored)))
  expect_match(colored[2], cli::col_cyan("step_pca()"), fixed = TRUE)
  expect_match(colored[2], cli::col_yellow(" [scores]"), fixed = TRUE)
  expect_match(colored[3], cli::col_magenta("contrast"), fixed = TRUE)
  expect_match(colored[4], cli::col_green("filtered_exp"), fixed = TRUE)
})

test_that("the default blueprint shares preprocessing between limma and PCA", {
  plan <- .compile_blueprint(blueprint_default())
  expect_identical(plan$main_exp, "node_1")
  expect_identical(
    unname(vapply(plan$nodes, function(node) node$step$id, "")),
    c("preprocess", "dea_limma", "volcano", "filter_sig_vars", "heatmap", "pca")
  )
  expect_identical(
    unname(vapply(plan$nodes, "[[", "", "parent")),
    c("root", "node_1", "node_2", "node_2", "node_4", "node_1")
  )
  extended <- .compile_blueprint(blueprint_default(
    enrich = TRUE,
    traits = TRUE
  ))
  steps <- vapply(extended$nodes, function(node) node$step$id, "")
  expect_true(all(
    c(
      "sig_enrich_go",
      "sig_enrich_kegg",
      "sig_enrich_reactome",
      "derive_traits"
    ) %in%
      steps
  ))
})

test_that("disabling default preprocessing makes limma and PCA independent roots", {
  plan <- .compile_blueprint(blueprint_default(preprocess = FALSE))
  expect_identical(plan$main_exp, "root")
  expect_identical(
    unname(vapply(plan$nodes, function(node) node$step$id, "")),
    c("dea_limma", "volcano", "filter_sig_vars", "heatmap", "pca")
  )
  expect_identical(
    unname(vapply(plan$nodes, "[[", "", "parent")),
    c("root", "node_1", "node_1", "node_3", "root")
  )
})
