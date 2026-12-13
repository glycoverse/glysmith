test_that("cluster filters follow the fitted axis, IDs and tree cut", {
  skip_if_not_installed("glystats", "0.16.0")
  skip_if_not_installed("ggdendro")
  x <- step_fixture()
  x$sample <- rev(colnames(x))
  res <- forge_analysis(
    x,
    blueprint(
      step_kmeans(centers = 2, nstart = 3, seed = 38) |>
        step_filter_cluster(clusters = 1),
      step_hclust(
        on = "sample",
        k_values = c(2, 3),
        dist.method = "manhattan",
        hclust.method = "average"
      ) |>
        step_filter_cluster(k = 3, clusters = c(1, 2))
    )
  )
  expect_nodes_ok(res)
  fit <- withr::with_seed(38, glystats::gly_kmeans(x, centers = 2, nstart = 3))
  expect_equal(res$tables$node_1__kmeans, fit$tidy_result)
  expect_equal(res$data$node_2, x[fit$tidy_result$cluster == 1, ])
  h <- glystats::gly_hclust(
    x,
    on = "sample",
    k_values = c(2, 3),
    dist.method = "manhattan",
    hclust.method = "average"
  )
  expect_equal(res$tables$node_3__hclust_clusters, h$tidy_result$clusters)
  expect_equal(res$data$node_4, x[, h$tidy_result$clusters$cluster_k3 %in% 1:2])
  expect_length(res$plots, 2)
  expect_no_error(ggplot2::ggplot_build(cast_plot(res, "node_3__hclust")))
  expect_error(step_dea_sam() |> step_filter_cluster(), "requires")
})

test_that("SOM reports exclusions, empty units and reproducible assignments", {
  skip_if_not_installed("glystats", "0.16.0")
  skip_if_not_installed("kohonen")
  x <- step_fixture()
  SummarizedExperiment::assay(x)[1, 1] <- NA_real_
  result <- forge_analysis(
    x,
    blueprint(
      step_som(grid = c(2, 2), topology = "hexagonal", seed = 77, rlen = 10) |>
        step_filter_cluster(clusters = 1:4)
    )
  )
  expect_nodes_ok(result)
  fit <- glystats::gly_som(
    x,
    grid = c(2, 2),
    topology = "hexagonal",
    seed = 77,
    rlen = 10
  )
  expect_equal(result$tables$node_1__som, fit$tidy_result)
  expect_equal(result$tables$node_1__som_units, fit$diagnostics$units)
  expect_equal(cast_exp(result), x[-1, ])
  expect_no_error(ggplot2::ggplot_build(cast_plot(result, "node_1__som")))
})
