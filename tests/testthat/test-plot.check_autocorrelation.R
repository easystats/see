test_that("`plot.see_check_autocorrelation()` works", {
  skip_if_not_installed("performance")
  skip_if_not(
    "acf" %in% names(attributes(performance::check_autocorrelation(lm(mpg ~ wt, mtcars)))),
    "performance version without autocorrelogram data"
  )

  m <- lm(mpg ~ wt + cyl + gear + disp, data = mtcars)
  set.seed(123)
  result <- performance::check_autocorrelation(m, maximum_lag = 8)
  p <- plot(result)
  expect_s3_class(p, "gg")

  dat <- ggplot2::ggplot_build(p)
  # layers: zero line, two bounds, one segment per lag
  expect_identical(
    unname(vapply(p$layers, function(l) class(l$geom)[1], character(1))),
    c("GeomHline", "GeomHline", "GeomSegment")
  )
  expect_shape(dat$data[[3]], nrow = 8L)
  expect_equal(dat$data[[3]]$y, attr(result, "acf")$ACF, ignore_attr = TRUE)
  expect_equal(
    sort(dat$data[[2]]$yintercept),
    c(-1, 1) * stats::qnorm(0.975) / sqrt(nrow(mtcars)),
    tolerance = 1e-10
  )
  expect_identical(p$labels$title, "Autocorrelation of Residuals")
})

test_that("`plot.see_check_autocorrelation()` errors without acf data", {
  skip_if_not_installed("performance")
  x <- structure(0.5, class = c("check_autocorrelation", "see_check_autocorrelation", "numeric"))
  expect_error(plot.see_check_autocorrelation(x), "no autocorrelation data")
})
