test_that("lightbeam geoms work correctly", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("vdiffr")

  beams <- data_beams()

  p <- ggplot2::ggplot(
    beams,
    ggplot2::aes(x = x, y = y, xend = xend, ymin = ymin, ymax = ymax)
  ) +
    geom_lightbeam()

  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "geom_lightbeam_1",
    fig = p,
    variant = snapshot_variant()
  )
})
