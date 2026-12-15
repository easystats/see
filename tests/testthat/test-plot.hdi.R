test_that("`plot.see_hdi()` works", {
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("ggridges")

  set.seed(123)
  result <- bayestestR::hdi(m_rstan)

  expect_s3_class(plot(result), "gg")
})

test_that("`plot.see_hdi()` snapshot", {
  skip_on_cran()
  skip_if_not_installed("vdiffr")
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("ggridges")
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")

  model <- insight::download_model("stanreg_lm_1")
  skip_if(is.null(model))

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
