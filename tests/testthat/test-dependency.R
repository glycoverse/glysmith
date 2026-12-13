test_that("step package dependencies are collected from a blueprint", {
  bp <- blueprint(
    br(NULL, name = "overview", route = step_ident_overview()) |>
      step_infer_structure()
  )

  pkgs <- collect_blueprint_packages(bp)

  expect_true(all(c("glyanno", "glydb", "glyrepr") %in% pkgs))
  expect_false("glyexp" %in% pkgs)
})

test_that("blueprint-scoped dependencies exclude unused glycoverse packages", {
  bp <- blueprint_default(enrich = FALSE, traits = FALSE)

  pkgs <- collect_blueprint_packages(bp)

  expect_false("glyanno" %in% pkgs)
  expect_false("glydb" %in% pkgs)
})

test_that("glyexp is a universal import, not an optional step dependency", {
  desc <- read.dcf(
    system.file("DESCRIPTION", package = "glysmith"),
    fields = c("Imports", "Suggests")
  )

  expect_match(desc[1, "Imports"], "glyexp")
  expect_no_match(desc[1, "Suggests"], "glyexp")
})

test_that("dependency install hint includes glycoverse r-universe repo", {
  hint <- format_dependency_install_hint(c("glydb", "pROC"))

  expect_true(any(grepl(
    "https://glycoverse.r-universe.dev",
    hint,
    fixed = TRUE
  )))
  expect_true(any(grepl("pak::pkg_install", hint, fixed = TRUE)))
  expect_true(any(grepl("glydb", hint, fixed = TRUE)))
  expect_true(any(grepl("pROC", hint, fixed = TRUE)))
})

test_that("dependency repos preserve existing repositories", {
  repos <- dependency_repos(c(
    CRAN = "@CRAN@",
    BioCsoft = "https://bioconductor.org/packages/release/bioc"
  ))

  expect_equal(unname(repos["glycoverse"]), "https://glycoverse.r-universe.dev")
  expect_equal(unname(repos["CRAN"]), "https://cloud.r-project.org")
  expect_equal(
    unname(repos["BioCsoft"]),
    "https://bioconductor.org/packages/release/bioc"
  )
})

test_that("dependency repos handle unnamed repository vectors", {
  expect_no_error(
    repos <- dependency_repos(c("https://cloud.r-project.org"))
  )

  expect_equal(unname(repos["glycoverse"]), "https://glycoverse.r-universe.dev")
  expect_equal(unname(repos["CRAN"]), "https://cloud.r-project.org")
})

test_that("check_glysmith_deps uses only blueprint packages", {
  bp <- blueprint(
    step(
      "custom",
      "Custom step",
      function(ctx) ctx,
      packages = "this_package_definitely_does_not_exist_12345"
    )
  )

  expect_error(
    check_glysmith_deps(blueprint = bp, action = "error"),
    "not installed"
  )
})

test_that("check_glysmith_deps validates blueprint input", {
  expect_error(
    check_glysmith_deps(blueprint = list(), action = "note"),
    "glysmith_blueprint"
  )
})

test_that("check_glysmith_deps validates action parameter", {
  expect_error(
    check_glysmith_deps(action = "invalid"),
    "must be one of"
  )
})


test_that("branch steps retain dependencies for blueprint preflight checks", {
  missing <- "this_package_definitely_does_not_exist_12345"
  bp <- blueprint(
    br(
      NULL,
      name = "analysis",
      route = step(
        "custom",
        "Custom step",
        function(ctx) ctx,
        packages = missing
      )
    )
  )

  expect_identical(collect_blueprint_packages(bp), missing)
  expect_error(
    check_glysmith_deps(blueprint = bp, action = "error"),
    "not installed"
  )
})

test_that("runtime dependency checks include released version requirements", {
  expect_identical(
    collect_blueprint_packages(blueprint(step_heatmap())),
    "glyvis"
  )
  expect_equal(
    .dependency_specs(c("glyvis", "glystats", "custom")),
    c("glyvis (>= 0.11.0)", "glystats (>= 0.16.0)", "custom")
  )
})

test_that("step_draw_glycans declares glydraw dependency", {
  expect_true("glydraw" %in% glycoverse_packages())
  expect_identical(
    collect_blueprint_packages(blueprint(step_draw_glycans())),
    "glydraw"
  )
  expect_identical(.dependency_specs("glydraw"), "glydraw (>= 0.10.0)")
})

test_that("all advertised cleaning and QC methods exist in glyclean", {
  skip_if_not_installed("glyclean")
  constructors <- list(
    impute = step_impute,
    normalize = step_normalize,
    remove = step_remove
  )
  for (family in names(constructors)) {
    choices <- eval(formals(constructors[[family]])$method, envir = baseenv())
    operations <- vapply(
      choices,
      function(method) .glyclean_method(family, method),
      character(1)
    )
    expect_length(setdiff(operations, getNamespaceExports("glyclean")), 0)
  }
  expect_length(
    setdiff(
      paste0("plot_", names(.qc_plot_descriptions)),
      getNamespaceExports("glyclean")
    ),
    0
  )
})
