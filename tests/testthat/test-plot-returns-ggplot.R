# plot() returns ggplot2-compatible objects that users can modify (#119)
test_that("plot() methods return objects that accept ggplot2 modifications", {
  skip_if_not_installed("performance")
  skip_if_not_installed("parameters")
  skip_if_not_installed("qqplotr")

  m <- lm(mpg ~ wt + cyl, data = mtcars)
  plots <- list(
    parameters = plot(parameters::model_parameters(m)),
    normality = plot(performance::check_normality(m)),
    heteroscedasticity = plot(performance::check_heteroscedasticity(m)),
    model = plot(performance::check_model(m, panel = TRUE))
  )
  for (nm in names(plots)) {
    expect_s3_class(plots[[nm]], "gg")
    modified <- plots[[nm]] + ggplot2::ggtitle("Custom title")
    expect_s3_class(modified, "gg")
    expect_identical(modified$labels$title, "Custom title", info = nm)
  }
})
