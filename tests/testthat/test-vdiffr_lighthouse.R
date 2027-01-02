skip_if_not_installed("vdiffr")
skip_if_not_installed("modelbased")
skip_if_not_installed("marginaleffects")

# Helper function for reproducible vdiffr tests
expect_doppelganger_with_seed <- function(title, fig, seed = 123) {
  set.seed(seed)
  vdiffr::expect_doppelganger(
    title = title,
    fig = fig,
    variant = snapshot_variant()
  )
}

test_that("lighthouse plots render correctly", {
  data(iris)

  model <- lm(Sepal.Width ~ Species, data = iris)
  contrasts <- modelbased::estimate_contrasts(model, contrast = "Species")
  means <- modelbased::estimate_means(model, by = "Species")

  expect_doppelganger_with_seed(
    title = "`plot.estimate_contrasts()` works - lighthouse",
    fig = plot(contrasts, means)
  )

  expect_doppelganger_with_seed(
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

  expect_doppelganger_with_seed(
    title = "`plot.estimate_contrasts()` works - lighthouse multiple",
    fig = plot(contrasts, means)
  )

  expect_doppelganger_with_seed(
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
  expect_doppelganger_with_seed(
    title = "`plot.estimate_contrasts()` proportions",
    fig = plot(contrasts, means)
  )

  set.seed(123)
  expect_doppelganger_with_seed(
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
  expect_doppelganger_with_seed(
    title = "`plot.estimate_contrasts()` emmeans labels-1",
    fig = plot_lighthouse(c("four", "six", "eight"), TRUE)
  )
  set.seed(123)
  expect_doppelganger_with_seed(
    title = "`plot.estimate_contrasts()` emmeans labels-2",
    fig = plot_lighthouse(c("four", "six", "eight"), FALSE)
  )
  set.seed(123)
  expect_doppelganger_with_seed(
    title = "`plot.estimate_contrasts()` emmeans labels-3",
    fig = plot_lighthouse(c("4", "6", "8"), TRUE)
  )
  set.seed(123)
  expect_doppelganger_with_seed(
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
    )],
    tolerance = 1e-7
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


test_that("lighthouse plots draw posterior draws as segments", {
  skip_if_not_installed("rstanarm")
  data(iris)

  model <- suppressWarnings(rstanarm::stan_glm(
    Sepal.Width ~ Species,
    data = iris,
    refresh = 0,
    iter = 400,
    chains = 2,
    seed = 1
  ))
  contrasts <- modelbased::estimate_contrasts(
    model,
    contrast = "Species",
    keep_iterations = 20
  )
  means <- modelbased::estimate_means(model, by = "Species")

  p <- plot(contrasts, means, show_draws = TRUE)
  expect_false(any(vapply(
    p$layers,
    function(i) inherits(i$geom, "GeomLightbeam"),
    logical(1)
  )))
  layer <- p$layers[[which(
    vapply(p$layers, function(i) inherits(i$geom, "GeomSegment"), logical(1))
  )]]
  # 3 contrasts with 20 draws each
  expect_shape(layer$data, nrow = 60L)
  # each draw ends at the mean of Level1 minus the draw of the contrast
  key <- paste(contrasts$Level1, contrasts$Level2)
  draw <- vapply(
    seq_len(nrow(layer$data)),
    function(i) {
      idx <- match(paste(layer$data$Level1[i], layer$data$Level2[i]), key)
      column <- sub("^[0-9]+_", "", layer$data$draw_group[i])
      contrasts[[column]][idx]
    },
    numeric(1)
  )
  expect_identical(layer$data$yend, layer$data$y - draw)
  # the draws centre on the estimate of the contrast
  shift <- layer$data$y - layer$data$yend
  center <- tapply(shift, paste(layer$data$Level1, layer$data$Level2), median)
  expect_equal(
    as.vector(center[key]),
    contrasts$Median,
    tolerance = 0.1
  )
  no_draws <- modelbased::estimate_contrasts(model, contrast = "Species")
  expect_error(
    plot(no_draws, means, show_draws = TRUE),
    regexp = "keep_iterations"
  )
  expect_error(plot(contrasts, means, show_draws = NA), regexp = "show_draws")
})
