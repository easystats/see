test_that("heatmap_fit() returns a plot with the model smooth", {
  model <- glm(vs ~ mpg + cyl, data = mtcars, family = binomial())
  set.seed(1)
  p <- heatmap_fit(model, reps = 50, n_grid = 20)
  expect_s3_class(p, "ggplot")
  built <- ggplot2::ggplot_build(p)
  expect_identical(nrow(built$data[[1]]), 400L)
  expect_true(all(built$data[[3]]$y >= 0 & built$data[[3]]$y <= 1))

  # vectors give the same plot as the model
  set.seed(1)
  p2 <- heatmap_fit(fitted(model), mtcars$vs, reps = 50, n_grid = 20)
  expect_identical(p2$layers[[3]]$data, p$layers[[3]]$data)
})

test_that("heatmap_fit() gives a darker cell far from a poor fit", {
  # predictions unrelated to the outcome: the smooth leaves the 45-degree line
  set.seed(2)
  predicted <- runif(200, 0.05, 0.95)
  outcome <- rbinom(200, 1, 0.5)
  set.seed(3)
  p <- heatmap_fit(predicted, outcome, reps = 100, n_grid = 20)
  heat <- p$layers[[1]]$data
  expect_identical(min(heat$p), 0)
  expect_true(all(heat$p >= 0 & heat$p <= 1))
})

test_that("heatmap_fit() validates input", {
  expect_error(heatmap_fit(c(0.2, 1.5), c(0, 1)), regexp = "between 0 and 1")
  expect_error(heatmap_fit(lm(mpg ~ wt, mtcars)), regexp = "binomial|probabilities")
  expect_error(
    heatmap_fit(glm(carb ~ wt, mtcars, family = poisson())),
    regexp = "binomial"
  )
})

test_that("heatmap_fit() renders correctly", {
  skip_on_cran()
  skip_if_not_installed("vdiffr")
  model <- glm(vs ~ mpg + cyl, data = mtcars, family = binomial())
  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "heatmap_fit",
    fig = heatmap_fit(model, reps = 100, n_grid = 25)
  )
})
