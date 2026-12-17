test_that("`plot.see_si()` works", {
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("logspline")

  set.seed(123)
  result <- bayestestR::si(m_rstan, verbose = FALSE)

  expect_s3_class(plot(result), "gg")
})

test_that("`plot.see_si()` snapshot", {
  skip_on_cran()
  skip_if_not_installed("vdiffr")
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("logspline")
  skip_if_not_installed("ggridges")
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")

  model <- insight::download_model("stanreg_lm_1")
  skip_if(is.null(model))

  set.seed(123)
  result <- bayestestR::si(model, verbose = FALSE)
  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "plot.si",
    fig = plot(result),
    variant = snapshot_variant()
  )

  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "plot.si support_only",
    fig = plot(result, support_only = TRUE),
    variant = snapshot_variant()
  )
})
