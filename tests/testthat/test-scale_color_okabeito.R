test_that("scale_color_okabeito() works correctly", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("vdiffr")

  # Discrete fill scale
  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "scale_fill_okabeito() default works",
    fig = ggplot2::ggplot(
      iris,
      ggplot2::aes(x = Species, y = Sepal.Length, fill = Species)
    ) +
      ggplot2::geom_boxplot() +
      theme_modern() +
      scale_fill_okabeito(),
    variant = snapshot_variant()
  )

  # Discrete color scale
  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "scale_color_okabeito() default works",
    fig = ggplot2::ggplot(
      iris,
      ggplot2::aes(x = Sepal.Length, y = Sepal.Width, color = Species)
    ) +
      ggplot2::geom_point(size = 3) +
      theme_modern() +
      scale_color_okabeito(),
    variant = snapshot_variant()
  )

  # Black first palette
  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "scale_fill_okabeito() black_first palette works",
    fig = ggplot2::ggplot(
      iris,
      ggplot2::aes(x = Species, y = Sepal.Length, fill = Species)
    ) +
      ggplot2::geom_violin() +
      theme_modern() +
      scale_fill_okabeito(palette = "black_first"),
    variant = snapshot_variant()
  )

  # Full original palette
  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "scale_color_okabeito() full_original palette works",
    fig = ggplot2::ggplot(
      iris,
      ggplot2::aes(x = Sepal.Length, y = Sepal.Width, color = Species)
    ) +
      ggplot2::geom_point(size = 3) +
      theme_modern() +
      scale_color_okabeito(palette = "full_original"),
    variant = snapshot_variant()
  )

  # Custom order
  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "scale_fill_okabeito() custom order works",
    fig = ggplot2::ggplot(
      iris,
      ggplot2::aes(x = Species, y = Sepal.Length, fill = Species)
    ) +
      ggplot2::geom_boxplot() +
      theme_modern() +
      scale_fill_okabeito(order = c(2, 4, 6)),
    variant = snapshot_variant()
  )

  # Reversed palette
  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "scale_color_okabeito() reversed works",
    fig = ggplot2::ggplot(
      iris,
      ggplot2::aes(x = Sepal.Length, y = Sepal.Width, color = Species)
    ) +
      ggplot2::geom_point(size = 3) +
      theme_modern() +
      scale_color_okabeito(reverse = TRUE),
    variant = snapshot_variant()
  )

  # Using aliases
  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "scale_fill_oi() alias works",
    fig = ggplot2::ggplot(
      iris,
      ggplot2::aes(x = Species, y = Sepal.Length, fill = Species)
    ) +
      ggplot2::geom_violin() +
      theme_modern() +
      scale_fill_oi(palette = "black_first"),
    variant = snapshot_variant()
  )
})

test_that("palette_okabeito() default palette is valid", {
  expect_silent(palette_okabeito())
  pal <- palette_okabeito()
  expect_identical(pal(3), unname(okabeito_palettes$full[1:3]))
  expect_identical(palette_oi()(2), pal(2))
})

test_that("palette_okabeito() accepts the documented palette names", {
  expect_silent(palette_okabeito("black_first_original"))
  pal <- palette_okabeito("black_first_original")
  expect_identical(pal(2), unname(okabeito_palettes$black_original[1:2]))
})
