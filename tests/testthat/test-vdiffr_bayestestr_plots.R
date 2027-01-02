test_that("bayestestR package plots rendered correctly", {
  # plot.see_bayesfactor_models() --------------------
  skip_if_not_installed("vdiffr")

  models <- lm_qsec()
  lm0 <- models$null
  lm1 <- models$drat
  lm2 <- models$wt
  lm3 <- models$both
  result <- bayestestR::bayesfactor_models(lm1, lm2, lm3, denominator = lm0)

  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "`plot.see_bayesfactor_models()` works - 1",
    fig = plot(result, n_pies = "one", value = "probability", sort = TRUE) +
      scale_fill_pizza(reverse = TRUE),
    variant = snapshot_variant()
  )

  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "`plot.see_bayesfactor_models()` works - 2",
    fig = plot(result, n_pies = "many", value = "BF", log = TRUE) +
      scale_fill_pizza(reverse = FALSE),
    variant = snapshot_variant()
  )
})
