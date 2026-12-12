skip_if_not_installed("performance")

m1 <- glm(vs ~ mpg, data = mtcars, family = binomial())
m2 <- glm(vs ~ mpg + cyl, data = mtcars, family = binomial())

# ePCP of Herron (1999), computed from its definition: the mean probability
# that the model assigns to the observed outcome
epcp <- function(model) {
  p <- fitted(model)
  mean(ifelse(mtcars$vs == 1, p, 1 - p))
}

test_that("plot.performance_pcp() draws the ePCP with its interval", {
  pcp <- performance::performance_pcp(m1)
  p <- plot(pcp)
  expect_s3_class(p, "ggplot")
  built <- ggplot2::ggplot_build(p)
  expect_equal(built$data[[1]]$y, epcp(m1), tolerance = 1e-8)
  # normal interval of the proportion, as in performance_pcp()
  half_width <- stats::qnorm(0.975) *
    sqrt(epcp(m1) * (1 - epcp(m1)) / nrow(mtcars))
  expect_equal(built$data[[2]]$ymin, epcp(m1) - half_width, tolerance = 1e-8)
  expect_equal(built$data[[2]]$ymax, epcp(m1) + half_width, tolerance = 1e-8)
})

test_that("plot.performance_pcp() draws several models side by side", {
  pcp1 <- performance::performance_pcp(m1)
  pcp2 <- performance::performance_pcp(m2)

  p <- plot(pcp1, pcp2, labels = c("mpg", "mpg + cyl"), show_null = TRUE)
  built <- ggplot2::ggplot_build(p)
  expect_equal(built$data[[1]]$y, c(epcp(m1), epcp(m2)), tolerance = 1e-8)
  expect_identical(levels(p$data$Model), c("mpg", "mpg + cyl"))
  expect_length(p$layers, 3L)
  expect_equal(built$data[[3]]$y, rep(pcp1$pcp_m0, 2), tolerance = 1e-8)

  # named arguments label the models
  p <- plot(pcp1, B = pcp2)
  expect_identical(levels(p$data$Model), c("Model 1", "B"))
  expect_length(p$layers, 2L)
})

test_that("plot.performance_pcp() validates its arguments", {
  pcp <- performance::performance_pcp(m1)
  expect_error(plot(pcp, labels = c("a", "b")), regexp = "labels")
  expect_error(plot(pcp, show_null = NA), regexp = "show_null")
})

test_that("plot.performance_pcp() renders correctly", {
  skip_on_cran()
  skip_if_not_installed("vdiffr")
  pcp1 <- performance::performance_pcp(m1)
  pcp2 <- performance::performance_pcp(m2)
  vdiffr::expect_doppelganger(
    title = "plot.performance_pcp",
    fig = plot(pcp1, pcp2, labels = c("mpg", "mpg + cyl"), show_null = TRUE)
  )
})
