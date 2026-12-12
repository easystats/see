test_that("`plot.see_check_distribution()` works", {
  skip_if_not_installed("randomForest")

  m <- lm_mtcars()
  result <- performance::check_distribution(m)

  expect_s3_class(plot(result), "gg")
})
