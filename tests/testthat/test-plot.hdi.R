test_that("`plot.see_hdi()` works", {
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("ggridges")

  set.seed(123)
  result <- bayestestR::hdi(m_rstan)

  expect_s3_class(plot(result), "gg")
})

test_that("`plot.see_hdi()` snapshot", {
  skip(
    "Error in `as.data.frame.default(data)`: cannot coerce class 'lm' to a data.frame"
  )
  skip_on_cran()
  skip_if_not_installed("vdiffr")
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("ggridges")
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")

  model <- insight::download_model("stanreg_lm_1")
  skip_if(is.null(model))

  insight::check_if_installed("rstanarm", quietly = TRUE)

  set.seed(123)
  result <- bayestestR::hdi(model, ci = c(0.5, 0.95))
  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "plot.hdi",
    fig = plot(result),
    variant = snapshot_variant()
  )

  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "plot.hdi show_intercept",
    fig = plot(result, show_intercept = TRUE, show_zero = FALSE),
    variant = snapshot_variant()
  )
})

test_that("`plot.see_hdi()` shows the gap between two regions of the same level", {
  skip_if_not_installed("ggridges")

  set.seed(123)
  draws <- c(rnorm(1000, -4), rnorm(1000, 4))
  result <- bayestestR::hdi(draws, ci = 0.8)
  regions <- rbind(result, result)
  regions$CI_low <- c(-5.5, 2.5)
  regions$CI_high <- c(-2.5, 5.5)

  out <- data_plot(regions, data = draws)
  inside <- (out$x >= -5.5 & out$x < -2.5) | (out$x >= 2.5 & out$x < 5.5)
  expect_identical(as.character(out$fill), ifelse(inside, "80%", "100%"))
  expect_s3_class(plot(regions, data = draws), "gg")

  # nested intervals
  result <- bayestestR::hdi(draws, ci = c(0.5, 0.8))
  out <- data_plot(result, data = draws)
  expected <- rep("100%", nrow(out))
  expected[out$x >= result$CI_low[2] & out$x < result$CI_high[2]] <- "80%"
  expected[out$x >= result$CI_low[1] & out$x < result$CI_high[1]] <- "50%"
  expect_identical(as.character(out$fill), expected)
})
