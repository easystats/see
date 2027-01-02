test_that("`plot.see_effectsize_table()` works", {
  skip_if_not_installed("vdiffr")
  m <- aov(mpg ~ factor(am) * factor(cyl), data = mtcars)
  result <- effectsize::eta_squared(m)
  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "aov - eta_squared - dot plot",
    fig = plot(result),
    variant = snapshot_variant()
  )
})

test_that("effect size equivalence plots can distinguish decisions by shape", {
  result <- effectsize::t_to_d(
    t = c(1, -1.3, -3, 2.3),
    df_error = c(40, 35, 40, 85)
  )
  result <- effectsize::equivalence_test(result, range = 1)

  default <- ggplot2::ggplot_build(plot(result))$data
  shaped <- ggplot2::ggplot_build(plot(result, show_shapes = TRUE))$data
  expected <- c(Accepted = 16, Rejected = 17, Undecided = 15)

  expect_length(unique(default[[2]]$shape), 1L)
  expect_identical(shaped[[2]]$shape, unname(expected[result$ROPE_Equivalence]))
  expect_identical(shaped[[2]]$colour, default[[2]]$colour)
  expect_identical(shaped[[1]], default[[1]])
})
