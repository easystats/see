skip_if_not_installed("lavaan")
skip_if_not_installed("parameters")

cfa_params <- function(meanstructure = FALSE, ...) {
  model <- lavaan::cfa(
    "visual =~ x1 + x2 + x3
     textual =~ x4 + x5 + x6",
    data = lavaan::HolzingerSwineford1939,
    meanstructure = meanstructure
  )
  parameters::model_parameters(model, ...)
}

test_that("data_plot() marks latent factors, not indicators, as latent", {
  dp <- data_plot(cfa_params())
  nodes <- dp$nodes

  expect_setequal(nodes$Name[nodes$Latent], c("visual", "textual"))
  expect_setequal(nodes$Name[!nodes$Latent], paste0("x", 1:6))
  expect_false(anyDuplicated(nodes$Name) > 0)
})

test_that("data_plot() errors clearly when a component has no paths", {
  expect_error(
    data_plot(cfa_params(), component = "regression", ci = FALSE),
    regexp = "No paths to plot"
  )
})


test_that("SEM plot data includes paths from the constant to the means", {
  params <- cfa_params(meanstructure = TRUE, component = c("loading", "mean"))
  means <- params[params$Component == "Mean", ]

  dp <- data_plot(params, ci = FALSE)
  mean_paths <- dp$edges[dp$edges$Component == "Mean", ]
  mean_node <- attr(dp, "mean_node")
  expect_identical(mean_node, "1")
  expect_true(mean_node %in% dp$nodes$Name)
  expect_identical(mean_paths$from, rep(mean_node, nrow(means)))
  expect_identical(mean_paths$to, means$To)
  expect_identical(mean_paths$Coefficient, means$Coefficient)

  no_means <- data_plot(params, component = "loading")
  expect_null(attr(no_means, "mean_node"))
  expect_false("Mean" %in% no_means$edges$Component)
})


test_that("the SEM constant node does not replace a variable named 1", {
  params <- cfa_params(meanstructure = TRUE, component = "mean")
  params$From[] <- "1"
  ordinary <- data_plot(params, component = "mean", ci = FALSE)
  expect_identical(attr(ordinary, "mean_node"), "1")

  params$To[[1]] <- "1"
  dp <- data_plot(params, component = "mean", ci = FALSE)

  expect_setequal(dp$nodes$Name, c("1", params$To[-1], attr(dp, "mean_node")))
  expect_false(identical(attr(dp, "mean_node"), "1"))
  expect_identical(dp$edges$to[[1]], "1")
})

test_that("mean-only SEM plots retain estimated latent means as latent nodes", {
  model <- lavaan::cfa(
    "visual =~ x1 + x2 + x3
     x1 ~ 0*1
     visual ~ 1",
    data = lavaan::HolzingerSwineford1939,
    meanstructure = TRUE
  )
  params <- parameters::model_parameters(model, component = c("loading", "mean"))
  dp <- data_plot(params, component = "mean", ci = FALSE)

  expect_setequal(dp$nodes$Name[dp$nodes$Latent], "visual")
  expect_setequal(dp$nodes$Name[!dp$nodes$Latent], c("1", "x1", "x2", "x3"))
})


test_that("SEM plots show the means as paths from a triangle labelled 1", {
  skip_if_not_installed("ggraph")
  skip_if_not_installed("tidygraph")
  params <- cfa_params(meanstructure = TRUE, component = "mean")
  p <- plot(
    data_plot(params, component = "mean", ci = FALSE),
    layout = "circle"
  )
  layers <- ggplot2::ggplot_build(p)$data
  points <- layers[[length(layers) - 1L]]
  text <- layers[[length(layers)]]

  expect_identical(points$shape[text$label == "1"], 2)
  expect_true(any(
    layers[[1]]$label == sprintf("%.2f", params$Coefficient[[1]])
  ))
})

test_that("`plot.see_parameters_sem()` snapshot", {
  skip_on_cran()
  skip_if_not_installed("vdiffr")
  skip_if_not_installed("ggraph")
  skip_if_not_installed("tidygraph")

  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "plot.parameters_sem",
    fig = plot(cfa_params()),
    variant = snapshot_variant()
  )
})
