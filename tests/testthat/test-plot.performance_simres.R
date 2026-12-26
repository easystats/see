skip_if_not_installed("DHARMa")

simulated_residuals <- function() {
  model <- stats::lm(mpg ~ wt, data = mtcars)
  sim <- performance::simulate_residuals(model, iterations = 50)
  sim$scaledResiduals <- seq(0.30, 0.85, length.out = nrow(mtcars))
  sim
}

test_that("uniform quantile residuals use the identity reference line", {
  checked <- performance::check_residuals(simulated_residuals())
  qq <- suppressMessages(plot(checked))
  line <- ggplot2::ggplot_build(qq)$data[[2]]

  if (requireNamespace("qqplotr", quietly = TRUE)) {
    expect_equal(line$y, line$x, tolerance = 1e-12)
  } else {
    expect_identical(line$intercept, 0)
    expect_identical(line$slope, 1)
  }
})

test_that("uniform residual detrending uses the theoretical quantiles", {
  skip_if_not_installed("qqplotr")
  sim <- simulated_residuals()
  qq <- plot(sim, detrend = TRUE)
  points <- ggplot2::ggplot_build(qq)$data[[3]]

  expect_true(qq$layers[[1]]$stat_params$identity)
  expect_equal(
    points$y,
    sort(sim$scaledResiduals) - points$x,
    tolerance = 1e-12
  )
})

test_that("normal-transformed quantile residuals use a fitted reference line", {
  qq <- suppressMessages(plot(simulated_residuals(), transform = stats::qnorm))
  line <- ggplot2::ggplot_build(qq)$data[[2]]

  expect_gt(sum(abs(line$y - line$x)), 0.1)
})

test_that("`plot.see_performance_simres()` snapshot", {
  skip_on_cran()
  skip_if_not_installed("vdiffr")
  skip_if_not_installed("qqplotr")
  skip_if_not_installed("DHARMa", minimum_version = "0.6.0")

  model <- stats::lm(mpg ~ wt, data = mtcars)
  set.seed(123)
  sim <- performance::simulate_residuals(model, iterations = 50)

  vdiffr::expect_doppelganger(
    title = "plot.performance_simres",
    fig = plot(sim),
    variant = snapshot_variant()
  )
})
