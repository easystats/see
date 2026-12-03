test_that("effect size tables can plot estimates without confidence intervals", {
  result <- effectsize::cohens_d(mpg ~ am, data = mtcars, ci = NULL)
  p <- plot(result)

  expect_s3_class(p, "ggplot")
  expect_identical(ggplot2::get_layer_data(p, 1)$x, result$Cohens_d)
})
