skip_if_not_installed("vdiffr")

# Helper function for reproducible vdiffr tests
expect_doppelganger_with_seed <- function(title, fig, seed = 123) {
  set.seed(seed)
  vdiffr::expect_doppelganger(
    title = title,
    fig = fig,
    variant = snapshot_variant()
  )
}

test_that("scale_color_ functions work correctly", {
  expect_doppelganger_with_seed(
    title = "scale_color_bluebrown_d() works",
    fig = ggplot(iris, aes(x = Species, y = Sepal.Length, fill = Species)) +
      geom_boxplot() +
      theme_modern() +
      scale_fill_bluebrown_d()
  )

  expect_doppelganger_with_seed(
    title = "scale_color_social() works",
    fig = ggplot(
      iris,
      aes(x = Petal.Length, y = Petal.Width, color = Sepal.Length)
    ) +
      geom_point() +
      theme_modern() +
      scale_color_social_c(palette = "rainbow")
  )

  expect_doppelganger_with_seed(
    title = "scale_color_social() default gradient works",
    fig = ggplot(
      iris,
      aes(x = Petal.Length, y = Petal.Width, color = Sepal.Length)
    ) +
      geom_point() +
      theme_modern() +
      scale_color_social(discrete = FALSE)
  )

  expect_doppelganger_with_seed(
    title = "scale_color_pizza_c() works",
    fig = ggplot(
      iris,
      aes(x = Petal.Length, y = Petal.Width, color = Sepal.Length)
    ) +
      geom_point() +
      theme_modern() +
      scale_color_pizza_c()
  )

  expect_doppelganger_with_seed(
    title = "scale_color_pizza_d() works",
    fig = ggplot(iris, aes(x = Species, y = Sepal.Length, fill = Species)) +
      geom_boxplot() +
      theme_modern() +
      scale_fill_pizza_d()
  )

  expect_doppelganger_with_seed(
    title = "scale_fill_metro_c() works",
    fig = ggplot(
      iris,
      aes(x = Petal.Length, y = Petal.Width, color = Sepal.Length)
    ) +
      geom_point() +
      theme_modern() +
      scale_color_metro_c(palette = "rainbow")
  )

  expect_doppelganger_with_seed(
    title = "scale_fill_metro_d() works",
    fig = ggplot(iris, aes(x = Species, y = Sepal.Length, fill = Species)) +
      geom_violin() +
      theme_modern() +
      scale_fill_metro_d(palette = "ice")
  )

  expect_doppelganger_with_seed(
    title = "scale_fill_material_c() works",
    fig = ggplot(
      iris,
      aes(x = Petal.Length, y = Petal.Width, color = Sepal.Length)
    ) +
      geom_point() +
      theme_modern() +
      scale_color_metro_c(palette = "rainbow")
  )

  expect_doppelganger_with_seed(
    title = "scale_fill_material_d() works",
    fig = ggplot(iris, aes(x = Species, y = Sepal.Length, fill = Species)) +
      geom_violin() +
      theme_modern() +
      scale_fill_metro_d(palette = "ice")
  )

  expect_doppelganger_with_seed(
    title = "scale_fill_see_c() works",
    fig = ggplot(
      iris,
      aes(x = Petal.Length, y = Petal.Width, color = Sepal.Length)
    ) +
      geom_point() +
      theme_modern() +
      scale_color_see_c(palette = "rainbow")
  )

  expect_doppelganger_with_seed(
    title = "scale_fill_see_d() works",
    fig = ggplot(iris, aes(x = Species, y = Sepal.Length, fill = Species)) +
      geom_boxplot() +
      theme_modern() +
      scale_fill_see_d()
  )

  expect_doppelganger_with_seed(
    title = "scale_fill_flat_d() works",
    fig = ggplot(iris, aes(x = Species, y = Sepal.Length, fill = Species)) +
      geom_boxplot() +
      theme_modern() +
      scale_fill_flat_d()
  )

  expect_doppelganger_with_seed(
    title = "scale_color_flat_c() works",
    fig = ggplot(
      iris,
      aes(x = Petal.Length, y = Petal.Width, color = Sepal.Length)
    ) +
      geom_point() +
      theme_modern() +
      scale_color_flat_c(palette = "rainbow")
  )
})
