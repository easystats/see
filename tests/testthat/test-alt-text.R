test_that("diagnostic plots carry alternative text (#127)", {
  skip_if_not_installed("performance")
  skip_if_not_installed("qqplotr")

  alt <- function(p) ggplot2::get_labs(p)$alt

  m <- lm(mpg ~ wt + cyl + gear + disp, data = mtcars)

  p <- plot(performance::check_normality(m))
  expect_match(alt(p), "Q-Q plot of the model residuals", fixed = TRUE)
  expect_match(alt(p), "p = ", fixed = TRUE)
  expect_match(alt(p), "consistent with normality", fixed = TRUE)

  p <- plot(performance::check_normality(m), type = "density")
  expect_match(alt(p), "Density plot", fixed = TRUE)

  p <- plot(performance::check_heteroscedasticity(m), data = m)
  expect_match(alt(p), "non-constant error variance", fixed = TRUE)
  expect_match(alt(p), "heteroscedasticity is detected", fixed = TRUE)

  m2 <- lm(len ~ supp + dose, data = ToothGrowth)
  p <- plot(performance::check_homogeneity(m2))
  expect_match(alt(p), "Bartlett", fixed = TRUE)

  m3 <- glm(am ~ wt, data = mtcars, family = binomial())
  br <- suppressMessages(performance::binned_residuals(m3))
  p <- plot(br)
  expect_match(alt(p), "bins are within the error bounds", fixed = TRUE)
})
