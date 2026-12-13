test_that("`plot.see_check_distribution()` works", {
  skip_if_not_installed("randomForest")

  m <- lm(mpg ~ wt + cyl + gear + disp, data = mtcars)
  result <- performance::check_distribution(m)

  expect_s3_class(plot(result), "gg")
})

test_that("`plot.see_check_distribution()` snapshot", {
  skip_on_cran()
  skip_if_not_installed("vdiffr")
  skip_if_not_installed("randomForest")

  m <- lm(mpg ~ wt + cyl + gear + disp, data = mtcars)
  set.seed(123)
  result <- performance::check_distribution(m)

  vdiffr::expect_doppelganger(
    title = "plot.check_distribution",
    fig = plot(result),
    variant = snapshot_variant()
  )
})

test_that("`plot.see_check_distribution_numeric()` snapshot", {
  skip_on_cran()
  skip_if_not_installed("vdiffr")
  skip_if_not_installed("randomForest")

  set.seed(123)
  result <- performance::check_distribution(mtcars$mpg)
  expect_s3_class(plot(result), "gg")

  vdiffr::expect_doppelganger(
    title = "plot.check_distribution numeric",
    fig = plot(result),
    variant = snapshot_variant()
  )
})
