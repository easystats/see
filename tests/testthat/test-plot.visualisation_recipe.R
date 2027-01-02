skip_on_cran()
skip_if_not_installed("vdiffr")
skip_if_not_installed("modelbased")
skip_if_not_installed("marginaleffects")

test_that("`plot.see_visualisation_recipe()` snapshot", {
  skip_if_not_installed("marginaleffects", minimum_version = "0.29.0")

  m <- lm(mpg ~ factor(cyl), data = mtcars)
  means <- modelbased::estimate_means(m, by = "cyl", verbose = FALSE)
  recipe <- datawizard::visualisation_recipe(means)
  expect_s3_class(plot(recipe), c("gg", "ggplot"))

  vdiffr::expect_doppelganger(
    title = "plot.visualisation_recipe",
    fig = plot(recipe),
    variant = snapshot_variant()
  )
})
