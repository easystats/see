skip_if_not_installed("vdiffr")
skip_if_not_installed("modelbased")
skip_if_not_installed("marginaleffects")

test_that("lighthouse plots render correctly", {
  data(iris)

  model <- lm(Sepal.Width ~ Species, data = iris)
  contrasts <- modelbased::estimate_contrasts(model, contrast = "Species")
  means <- modelbased::estimate_means(model, by = "Species")

  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "`plot.estimate_contrasts()` works - lighthouse",
    fig = plot(contrasts, means)
  )

  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "`plot.estimate_contrasts()` works - lighthouse, with data",
    fig = plot(contrasts, means, show_data = TRUE)
  )

  data(mtcars)
  model <- lm(mpg ~ cyl * am, data = mtcars)
  means <- modelbased::estimate_means(model, by = c("cyl", "am"))
  contrasts <- modelbased::estimate_contrasts(
    model,
    contrast = c("am", "cyl")
  )

  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "`plot.estimate_contrasts()` works - lighthouse multiple",
    fig = plot(contrasts, means)
  )

  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "`plot.estimate_contrasts()` works - lighthouse multiple, with data",
    fig = plot(contrasts, means, show_data = TRUE)
  )
})


test_that("lighthouse for proportions render correctly", {
  data(mtcars)
  model <- glm(vs ~ am, data = mtcars, family = binomial)
  means <- modelbased::estimate_means(model, by = "am")
  contrasts <- modelbased::estimate_contrasts(model, contrast = "am")

  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "`plot.estimate_contrasts()` proportions",
    fig = plot(contrasts, means)
  )

  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "`plot.estimate_contrasts()` proportions, with data",
    fig = plot(contrasts, means, show_data = TRUE)
  )
})


test_that("lighthouse plots match the labels of emmeans contrasts", {
  skip_if_not_installed("emmeans")
  plot_lighthouse <- function(labels, joint) {
    d <- mtcars
    d$lvl <- factor(d$cyl, labels = labels)
    d$am <- factor(d$am, labels = c("auto", "manual"))
    contrast <- if (joint) c("am", "lvl") else "lvl"
    model <- stats::lm(
      if (joint) mpg ~ am * lvl else mpg ~ lvl,
      data = d
    )
    plot(
      modelbased::estimate_contrasts(
        model,
        contrast = contrast,
        backend = "emmeans"
      ),
      modelbased::estimate_means(model, by = contrast, backend = "emmeans")
    )
  }

  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "`plot.estimate_contrasts()` emmeans labels-1",
    fig = plot_lighthouse(c("four", "six", "eight"), TRUE)
  )
  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "`plot.estimate_contrasts()` emmeans labels-2",
    fig = plot_lighthouse(c("four", "six", "eight"), FALSE)
  )
  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "`plot.estimate_contrasts()` emmeans labels-3",
    fig = plot_lighthouse(c("4", "6", "8"), TRUE)
  )
  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "`plot.estimate_contrasts()` emmeans labels-4",
    fig = plot_lighthouse(c("4", "6", "8"), FALSE)
  )
})

test_that("lighthouse plots draw the estimate of each contrast", {
  data(iris)

  model <- lm(Sepal.Width ~ Species, data = iris)
  contrasts <- modelbased::estimate_contrasts(model, contrast = "Species")
  means <- modelbased::estimate_means(model, by = "Species")

  p <- plot(contrasts, means, show_difference = TRUE)
  layer <- p$layers[[which(
    vapply(p$layers, function(i) inherits(i$geom, "GeomSegment"), logical(1))
  )]]
  expect_equal(
    layer$data$yend,
    layer$data$y - contrasts$Difference[match(
      paste(layer$data$Level1, layer$data$Level2),
      paste(contrasts$Level1, contrasts$Level2)
    )]
  )
  expect_error(
    plot(contrasts, means, show_difference = NA),
    regexp = "show_difference"
  )

  vdiffr::expect_doppelganger(
    title = "`plot.estimate_contrasts()` works - lighthouse, with difference",
    fig = plot(contrasts, means, show_difference = TRUE)
  )
})
