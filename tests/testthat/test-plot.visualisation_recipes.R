skip_if_not_installed("modelbased")

test_that("`plot.see_visualisation_recipes()` returns the panels without drawing", {
  skip_if_not_installed("marginaleffects", minimum_version = "0.29.0")

  m <- lm(mpg ~ factor(cyl), data = mtcars)
  means <- modelbased::estimate_means(m, by = "cyl", verbose = FALSE)
  recipe <- datawizard::visualisation_recipe(means)
  recipes <- structure(
    list(p1 = recipe, p2 = recipe),
    class = "see_visualisation_recipes"
  )

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  p <- plot(recipes)
  expect_s3_class(p, c("see_panel", "patchwork"))
  expect_length(grid::grid.ls(print = FALSE)$name, 0)
  expect_s3_class(p & ggplot2::theme_bw(), "see_panel")
  expect_no_error(print(p))
  expect_length(grid::grid.ls(recursive = FALSE, print = FALSE)$name, 1)
})
