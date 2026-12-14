skip_on_cran()
skip_if_not_installed("vdiffr")
skip_if_not_installed("brms")
skip_if_not_installed("curl")
skip_if_offline()
skip_if_not_installed("httr2")

test_that("`plot.see_parameters_brms_meta()` snapshot", {
  model <- insight::download_model("brms_meta_1")
  skip_if(is.null(model))

  set.seed(123)
  result <- parameters::model_parameters(model)
  expect_s3_class(plot(result), c("gg", "ggplot"))

  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "plot.parameters_brms_meta",
    fig = plot(result),
    variant = snapshot_variant()
  )
})
