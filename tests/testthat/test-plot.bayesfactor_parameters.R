skip_on_cran()
skip_if_not_installed("vdiffr")
skip_if_not_installed("logspline")
skip_if_not_installed("ggridges")

test_that("`plot.see_bayesfactor_parameters()` snapshot", {
  posterior <- bayestestR::distribution_normal(1000, mean = 0.4, sd = 0.2)
  prior <- bayestestR::distribution_normal(1000, mean = 0, sd = 1)
  result <- bayestestR::bayesfactor_parameters(
    posterior,
    prior,
    verbose = FALSE
  )
  expect_s3_class(plot(result), c("gg", "ggplot"))

  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "plot.bayesfactor_parameters",
    fig = plot(result),
    variant = snapshot_variant()
  )
})
