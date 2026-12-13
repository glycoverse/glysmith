network_fixture <- function(structures) {
  x <- glyexp::real_experiment[seq_along(structures), 1:4]
  info <- .get_var_info(x)
  info$glycan_structure <- glyrepr::as_glycan_structure(structures)
  info$glycan_composition <- glyrepr::as_glycan_composition(
    info$glycan_structure
  )
  .set_var_info(x, info)
}

test_that("duplicate glycoforms and shared precursors yield one directed graph", {
  skip_if_not_installed("glyenzy", "0.11.0")
  skip_if_not_installed("ggraph")
  x <- network_fixture(c(
    "Gal(b1-3)GalNAc(a1-",
    "Gal(b1-3)GalNAc(a1-",
    "Neu5Ac(a2-3)Gal(b1-3)GalNAc(a1-",
    NA
  ))
  r <- forge_analysis(x, blueprint(step_biosynthesis_network()))
  expect_nodes_ok(r)
  g <- cast_data(r, "node_1__biosynthesis_network")
  expect_s3_class(g, "glyenzy_biosynthesis_network")
  expect_true(igraph::is_directed(g))
  expect_equal(sum(igraph::vertex_attr(g, "target")), 2)
  expect_equal(igraph::ecount(g), 2)
  expect_true(all(r$tables$node_1__biosynthesis_edges$is_virtual))
  features <- r$tables$node_1__biosynthesis_features
  expect_identical(features$node, c(1L, 1L, 2L, NA_integer_))
  expect_equal(features$status[4], "missing")
  expect_length(r$plots, 1)
  expect_no_error(ggplot2::ggplot_build(cast_plot(
    r,
    "node_1__biosynthesis_network"
  )))
})

test_that("known enzyme tracing returns its candidates and preserves unresolved targets", {
  skip_if_not_installed("glyenzy", "0.11.0")
  x <- network_fixture(c(
    "Gal(b1-3)GalNAc(a1-",
    "Neu5Ac(a2-3)Gal(b1-3)GalNAc(a1-"
  ))
  r <- forge_analysis(
    x,
    blueprint(step_biosynthesis_network(
      method = "known",
      enzymes = "C1GALT1",
      max_steps = 1L,
      plot = "overview"
    ))
  )
  expect_nodes_ok(r)
  expect_equal(r$tables$node_1__biosynthesis_edges$enzyme, "C1GALT1")
  expect_identical(
    r$tables$node_1__biosynthesis_features$status,
    c("target", "unreachable")
  )
  expect_no_error(ggplot2::ggplot_build(cast_plot(
    r,
    "node_1__biosynthesis_network"
  )))
})

test_that("an incompatible structure is represented without inventing an edge", {
  skip_if_not_installed("glyenzy", "0.11.0")
  x <- network_fixture(c("Gal(b1-?)GalNAc(a1-"))
  result <- forge_analysis(
    x,
    blueprint(step_biosynthesis_network(plot = "overview"))
  )
  expect_nodes_ok(result)
  expect_identical(
    result$tables$node_1__biosynthesis_nodes$status,
    "unsupported"
  )
  expect_equal(nrow(result$tables$node_1__biosynthesis_edges), 0)
  expect_no_error(ggplot2::ggplot_build(cast_plot(
    result,
    "node_1__biosynthesis_network"
  )))
})
