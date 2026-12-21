skip_if_not_installed("insight", minimum_version = "1.8.0")

test_that("`plot.see_estimate_contrasts()` works", {
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("emmeans")
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("collapse")

  model <- stan_glm(Sepal.Width ~ Species, data = iris, refresh = 0)
  contrasts <- modelbased::estimate_contrasts(model, contrast = "Species")
  means <- modelbased::estimate_means(model, by = "Species")
  expect_s3_class(plot(contrasts, means), "gg")
})


# contrasts of `am` within each level of `cyl`
contrasts_by_fixture <- function() {
  d <- mtcars
  d$cyl <- factor(d$cyl)
  d$am <- factor(d$am, labels = c("auto", "manual"))
  model <- lm(mpg ~ cyl * am, data = d)
  list(
    data = d,
    model = model,
    means = modelbased::estimate_means(model, by = c("cyl", "am")),
    contrasts = modelbased::estimate_contrasts(
      model,
      contrast = "am",
      by = "cyl"
    )
  )
}

# insight 1.7.0.15 and later report scale() as an unknown transformation
# (easystats/insight#1324); earlier versions report it as the identity
scale_is_identity <- function() {
  identical(
    insight::find_transformation(lm(scale(mpg) ~ am, data = mtcars)),
    "identity"
  )
}

contrasts_iris <- function(data = iris) {
  model <- lm(Sepal.Width ~ Species, data = data)
  list(
    means = modelbased::estimate_means(model, by = "Species"),
    contrasts = modelbased::estimate_contrasts(model, contrast = "Species")
  )
}

layer_index <- function(p, geom) {
  which(vapply(p$layers, function(l) inherits(l$geom, geom), logical(1)))
}

# the beams of a lighthouse plot as three polygon rows per contrast: the
# start (x, y), then (xend, ymin) and (xend, ymax)
beam_polygons <- function(beams) {
  corner <- function(x, y) {
    rows <- beams
    rows$x <- x
    rows$y <- y
    rows
  }
  rbind(
    corner(beams$x, beams$y),
    corner(beams$xend, beams$ymin),
    corner(beams$xend, beams$ymax)
  )
}


test_that("lighthouses of contrasts with `by` use the means of their `by` level", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  fx <- contrasts_by_fixture()
  contrasts <- fx$contrasts
  means <- fx$means
  polygons <- data_plot(contrasts, means)$geom_polygon

  expect_shape(contrasts, nrow = 3L)
  expect_true("cyl" %in% names(polygons))
  expect_shape(polygons, nrow = 9L)

  for (i in seq_len(nrow(contrasts))) {
    level1 <- as.character(contrasts$Level1[i])
    level2 <- as.character(contrasts$Level2[i])
    cyl <- as.character(contrasts$cyl[i])
    rows <- polygons[
      as.character(polygons$Level1) == level1 &
        as.character(polygons$Level2) == level2 &
        as.character(polygons$cyl) == cyl,
    ]
    expect_shape(rows, nrow = 3L)

    mean1 <- means$Mean[
      as.character(means$am) == level1 & as.character(means$cyl) == cyl
    ]
    expect_length(mean1, 1)
    expect_equal(
      rows$y[as.character(rows$x) == level1],
      mean1,
      tolerance = 1e-8
    )
    expect_equal(
      sort(rows$y[as.character(rows$x) == level2]),
      sort(c(mean1 - contrasts$CI_high[i], mean1 - contrasts$CI_low[i])),
      tolerance = 1e-8
    )
  }
})


test_that("the x axis of lighthouse plots is the contrast variable, in level order", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  fx <- contrasts_by_fixture()
  dp <- data_plot(fx$contrasts, fx$means)
  expect_identical(names(fx$means)[1], "cyl")
  expect_true(all(as.character(dp$geom_polygon$x) %in% c("auto", "manual")))
  expect_true(all(as.character(dp$geom_pointrange$x) %in% c("auto", "manual")))
  expect_identical(attr(dp, "info")$xlab, "am")

  built <- ggplot2::ggplot_build(plot(fx$contrasts, fx$means))
  for (panel_params in built$layout$panel_params) {
    expect_identical(panel_params$x$get_limits(), c("auto", "manual"))
  }

  ir <- contrasts_iris()
  polygons <- data_plot(ir$contrasts, ir$means)$geom_polygon
  expect_identical(
    as.vector(table(polygons$group)),
    rep(3L, nrow(ir$contrasts))
  )
  built <- ggplot2::ggplot_build(plot(ir$contrasts, ir$means))
  expect_identical(
    built$layout$panel_params[[1]]$x$get_limits(),
    c("setosa", "versicolor", "virginica")
  )

  iris2 <- iris
  iris2$Species <- factor(
    iris2$Species,
    levels = c("virginica", "setosa", "versicolor")
  )
  ir2 <- contrasts_iris(iris2)
  built <- ggplot2::ggplot_build(plot(ir2$contrasts, ir2$means))
  expect_identical(
    built$layout$panel_params[[1]]$x$get_limits(),
    c("virginica", "setosa", "versicolor")
  )
})


test_that("lighthouse plots of contrasts with `by` get one facet per `by` level", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  fx <- contrasts_by_fixture()
  p <- plot(fx$contrasts, fx$means)
  expect_s3_class(p$facet, "FacetWrap")
  expect_named(p$facet$params$facets, "cyl")

  built <- ggplot2::ggplot_build(p)
  expect_shape(built$layout$layout, nrow = 3L)
  polygons <- built$data[[layer_index(p, "GeomLightbeam")]]
  pointranges <- built$data[[layer_index(p, "GeomPointrange")]]
  for (panel in 1:3) {
    expect_length(unique(polygons$group[polygons$PANEL == panel]), 1)
    expect_identical(sum(pointranges$PANEL == panel), 2L)
  }

  ir <- contrasts_iris()
  expect_s3_class(plot(ir$contrasts, ir$means)$facet, "FacetNull")
})


test_that("lighthouse plots stop for means without the `by` columns", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  fx <- contrasts_by_fixture()
  means_am <- modelbased::estimate_means(fx$model, by = "am")
  expect_error(data_plot(fx$contrasts, means_am), regexp = "cyl")
  expect_error(data_plot(fx$contrasts, means_am), regexp = "lack")
})


# joint contrasts of `am` and `cyl`
joint_contrasts_fixture <- function(d) {
  model <- lm(mpg ~ cyl * am, data = d)
  list(
    means = modelbased::estimate_means(model, by = c("cyl", "am")),
    contrasts = modelbased::estimate_contrasts(model, contrast = c("am", "cyl"))
  )
}


test_that("joint contrasts get one lighthouse per contrast from the matching means", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  jf <- joint_contrasts_fixture(contrasts_by_fixture()$data)
  jc <- jf$contrasts
  means <- jf$means
  polygons <- data_plot(jc, means)$geom_polygon

  expect_shape(jc, nrow = 15L)
  expect_identical(as.vector(table(polygons$group)), rep(3L, 15))

  means_labels <- paste(means$am, means$cyl, sep = ", ")
  for (i in seq_len(nrow(jc))) {
    level1 <- as.character(jc$Level1[i])
    level2 <- as.character(jc$Level2[i])
    rows <- polygons[polygons$group == i, ]
    mean1 <- means$Mean[means_labels == level1]
    expect_length(mean1, 1)
    expect_equal(
      rows$y[as.character(rows$x) == level1],
      mean1,
      tolerance = 1e-8
    )
    expect_equal(
      sort(rows$y[as.character(rows$x) == level2]),
      sort(c(mean1 - jc$CI_high[i], mean1 - jc$CI_low[i])),
      tolerance = 1e-8
    )
  }
})


test_that("the x axis of joint contrasts shows combined levels in level order", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  d <- contrasts_by_fixture()$data
  x_limits <- function(jf) {
    built <- ggplot2::ggplot_build(plot(jf$contrasts, jf$means))
    built$layout$panel_params[[1]]$x$get_limits()
  }

  jf <- joint_contrasts_fixture(d)
  expect_identical(
    x_limits(jf),
    c("auto, 4", "auto, 6", "auto, 8", "manual, 4", "manual, 6", "manual, 8")
  )
  expect_identical(
    attr(data_plot(jf$contrasts, jf$means), "info")$xlab,
    "am, cyl"
  )

  d_am <- d
  d_am$am <- factor(d_am$am, levels = c("manual", "auto"))
  expect_identical(
    x_limits(joint_contrasts_fixture(d_am)),
    c("manual, 4", "manual, 6", "manual, 8", "auto, 4", "auto, 6", "auto, 8")
  )

  d_cyl <- d
  d_cyl$cyl <- factor(d_cyl$cyl, levels = c("8", "4", "6"))
  expect_identical(
    x_limits(joint_contrasts_fixture(d_cyl)),
    c("auto, 8", "auto, 4", "auto, 6", "manual, 8", "manual, 4", "manual, 6")
  )
})


test_that("joint contrasts without matching means give one warning", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  jf <- joint_contrasts_fixture(contrasts_by_fixture()$data)
  partial_means <- as.data.frame(jf$means)[-1, ]
  warnings <- testthat::capture_warnings({
    dp <- data_plot(jf$contrasts, partial_means)
  })
  expect_length(warnings, 1)
  expect_length(gregexpr("are not drawn", warnings, fixed = TRUE)[[1]], 1)
  expect_match(warnings, "5 of 15 contrasts are not drawn")
  expect_match(warnings, "combinations of levels of am, cyl")
  expect_identical(as.vector(table(dp$geom_polygon$group)), rep(3L, 10))
})


# three crossed factors with two levels each
contrasts_factorial_data <- function() {
  set.seed(1)
  s <- expand.grid(
    a = factor(c("a1", "a2")),
    b = factor(c("b1", "b2")),
    f = factor(c("f1", "f2")),
    rep = 1:10
  )
  s$y <- rnorm(nrow(s))
  s
}

polygon_rows_per_contrast <- function(polygons) {
  as.vector(table(polygons$group))
}


test_that("joint contrasts with `by` get one facet per `by` level", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  s <- contrasts_factorial_data()
  m3 <- lm(y ~ a * b * f, data = s)
  means3 <- modelbased::estimate_means(m3, by = c("a", "b", "f"))
  jc3 <- modelbased::estimate_contrasts(m3, contrast = c("a", "b"), by = "f")

  p <- plot(jc3, means3)
  expect_s3_class(p$facet, "FacetWrap")
  expect_named(p$facet$params$facets, "f")

  built <- ggplot2::ggplot_build(p)
  expect_shape(built$layout$layout, nrow = 2L)
  polygons <- built$data[[layer_index(p, "GeomLightbeam")]]
  pointranges <- built$data[[layer_index(p, "GeomPointrange")]]
  for (panel in 1:2) {
    expect_length(unique(polygons$group[polygons$PANEL == panel]), 6)
    expect_identical(sum(pointranges$PANEL == panel), 4L)
  }

  polygons <- data_plot(jc3, means3)$geom_polygon
  expect_shape(jc3, nrow = 12L)
  expect_identical(polygon_rows_per_contrast(polygons), rep(3L, 12))

  means_labels <- paste(means3$a, means3$b, sep = ", ")
  for (i in seq_len(nrow(jc3))) {
    level1 <- as.character(jc3$Level1[i])
    rows <- polygons[polygons$group == i, ]
    mean1 <- means3$Mean[
      means_labels == level1 & as.character(means3$f) == as.character(jc3$f[i])
    ]
    expect_length(mean1, 1)
    expect_equal(
      rows$y[as.character(rows$x) == level1],
      mean1,
      tolerance = 1e-8
    )
  }
})


test_that("lighthouse plots accept `contrast` and `by` given with target values", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  model <- lm(Sepal.Width ~ Species, data = iris)
  contrasts <- modelbased::estimate_contrasts(
    model,
    contrast = "Species=c('setosa','virginica')"
  )
  means <- modelbased::estimate_means(model, by = "Species")
  dp <- data_plot(contrasts, means)
  expect_identical(attr(dp, "info")$xlab, "Species")
  expect_identical(polygon_rows_per_contrast(dp$geom_polygon), 3L)

  d <- mtcars
  d$am <- factor(d$am, labels = c("auto", "manual"))
  model <- lm(mpg ~ am * wt, data = d)
  contrasts <- modelbased::estimate_contrasts(
    model,
    contrast = "am",
    by = "wt=c(2,3)"
  )
  means <- modelbased::estimate_means(model, by = c("am", "wt=c(2,3)"))
  dp <- data_plot(contrasts, means)
  expect_identical(
    polygon_rows_per_contrast(dp$geom_polygon),
    rep(3L, nrow(contrasts))
  )
  p <- plot(contrasts, means)
  expect_named(p$facet$params$facets, "wt")
})


test_that("lighthouse plots stop when the means have extra rows and warn when rows are missing", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  s <- contrasts_factorial_data()
  model <- lm(y ~ a * b * f, data = s)
  finer_means <- modelbased::estimate_means(model, by = c("a", "b", "f"))

  contrasts <- modelbased::estimate_contrasts(model, contrast = "a", by = "b")
  expect_error(data_plot(contrasts, finer_means), regexp = "more than one row")

  contrasts <- modelbased::estimate_contrasts(model, contrast = "a")
  expect_error(data_plot(contrasts, finer_means), regexp = "more than one row")

  fx <- contrasts_by_fixture()
  partial_means <- as.data.frame(fx$means)
  partial_means <- partial_means[partial_means$cyl != "8", ]
  expect_warning(
    {
      dp <- data_plot(fx$contrasts, partial_means)
    },
    regexp = "1 of 3 contrasts are not drawn"
  )
  expect_identical(polygon_rows_per_contrast(dp$geom_polygon), rep(3L, 2))
})


test_that("lighthouse plots warn on trt_vs_ctrl and stop on contrasts without Level1 and Level2", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  fx <- contrasts_by_fixture()
  model <- lm(mpg ~ cyl, data = fx$data)
  contrasts <- modelbased::estimate_contrasts(
    model,
    contrast = "cyl",
    comparison = "trt_vs_ctrl"
  )
  means <- modelbased::estimate_means(model, by = "cyl")
  expect_warning(
    {
      dp <- data_plot(contrasts, means)
    },
    regexp = "1 of 1 contrasts are not drawn"
  )
  expect_shape(dp$geom_polygon, nrow = 0L)

  contrasts <- modelbased::estimate_contrasts(
    model,
    contrast = "cyl",
    comparison = "poly"
  )
  expect_error(data_plot(contrasts, means), regexp = "Level1")
})


test_that("lighthouse plots keep `by` and contrast variables named like plot columns", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  s <- contrasts_factorial_data()
  s <- data.frame(a = s$a, x = s$b, y = s$f, out = s$y)
  model <- lm(out ~ a * x * y, data = s)

  for (by in c("x", "y")) {
    contrasts <- modelbased::estimate_contrasts(model, contrast = "a", by = by)
    means <- modelbased::estimate_means(model, by = c("a", by))
    dp <- data_plot(contrasts, means)
    expect_identical(polygon_rows_per_contrast(dp$geom_polygon), rep(3L, 2))
    built <- ggplot2::ggplot_build(plot(contrasts, means))
    expect_shape(built$layout$layout, nrow = 2L)
  }

  # the contrasted variable is named y
  contrasts <- modelbased::estimate_contrasts(model, contrast = "y", by = "a")
  means <- modelbased::estimate_means(model, by = c("a", "y"))
  polygons <- data_plot(contrasts, means)$geom_polygon
  for (i in seq_len(nrow(contrasts))) {
    level1 <- as.character(contrasts$Level1[i])
    a <- as.character(contrasts$a[i])
    tip <- polygons$y[
      polygons$group == i & as.character(polygons$x) == level1
    ]
    expected <- means$Mean[
      as.character(means$y) == level1 & as.character(means$a) == a
    ]
    expect_equal(tip, expected, tolerance = 1e-8)
  }
})


test_that("the suggested estimate_means() call can be pasted", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  model <- lm(Sepal.Width ~ Species, data = iris)
  contrasts <- modelbased::estimate_contrasts(
    model,
    contrast = 'Species=c("setosa","virginica")'
  )
  means <- as.data.frame(modelbased::estimate_means(model, by = "Species"))
  names(means)[1] <- "Group"
  expect_error(
    data_plot(contrasts, means),
    regexp = 'c("Species=c(\\"setosa\\",\\"virginica\\")")',
    fixed = TRUE
  )
})


test_that("lighthouse plots work with two, numeric, and character `by` variables", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  # two `by` variables, means in another column order
  s <- contrasts_factorial_data()
  model <- lm(y ~ a * b * f, data = s)
  contrasts <- modelbased::estimate_contrasts(
    model,
    contrast = "a",
    by = c("b", "f")
  )
  means <- modelbased::estimate_means(model, by = c("f", "b", "a"))
  dp <- data_plot(contrasts, means)
  expect_identical(polygon_rows_per_contrast(dp$geom_polygon), rep(3L, 4))
  p <- plot(contrasts, means)
  expect_named(p$facet$params$facets, c("b", "f"))
  expect_shape(ggplot2::ggplot_build(p)$layout$layout, nrow = 4L)

  # numeric `by` variable
  model <- lm(Sepal.Width ~ Species * Petal.Length, data = iris)
  contrasts <- modelbased::estimate_contrasts(
    model,
    contrast = "Species",
    by = "Petal.Length"
  )
  means <- modelbased::estimate_means(model, by = c("Species", "Petal.Length"))
  dp <- data_plot(contrasts, means)
  expect_identical(
    polygon_rows_per_contrast(dp$geom_polygon),
    rep(3L, nrow(contrasts))
  )

  # character contrast and `by` variables
  d <- mtcars
  d$cyl <- as.character(d$cyl)
  d$am <- ifelse(d$am == 1, "manual", "auto")
  model <- lm(mpg ~ cyl * am, data = d)
  contrasts <- modelbased::estimate_contrasts(
    model,
    contrast = "am",
    by = "cyl"
  )
  means <- modelbased::estimate_means(model, by = c("cyl", "am"))
  dp <- data_plot(contrasts, means)
  expect_identical(polygon_rows_per_contrast(dp$geom_polygon), rep(3L, 3))
  expect_identical(levels(dp$geom_pointrange$x), c("auto", "manual"))
})


# messages are wrapped, so they are matched with single spaces
error_text <- function(expr) {
  gsub("\\s+", " ", conditionMessage(expect_error(expr)))
}

# each lighthouse starts at the estimate of Level1 and spans, at Level2, that
# estimate minus the interval of the difference ("difference") or divided by
# the interval of the ratio ("ratio")
expect_lighthouses <- function(
  polygons,
  contrasts,
  means,
  x_name,
  y_name = "Mean",
  geometry = "difference",
  by = NULL
) {
  for (i in seq_len(nrow(contrasts))) {
    level1 <- as.character(contrasts$Level1[i])
    level2 <- as.character(contrasts$Level2[i])
    rows <- polygons[polygons$group == i, ]
    expect_shape(rows, nrow = 3L)

    keep <- as.character(means[[x_name]]) == level1
    for (b in by) {
      keep <- keep & as.character(means[[b]]) == as.character(contrasts[[b]][i])
    }
    estimate1 <- means[[y_name]][keep]
    expect_length(estimate1, 1)
    expect_equal(
      rows$y[as.character(rows$x) == level1],
      estimate1,
      tolerance = 1e-8
    )

    ci <- c(contrasts$CI_low[i], contrasts$CI_high[i])
    tips <- if (geometry == "ratio") estimate1 / ci else estimate1 - ci
    expect_equal(
      sort(rows$y[as.character(rows$x) == level2]),
      sort(tips),
      tolerance = 1e-8
    )
  }
}

# a logistic model of vs, with probabilities as the means
binomial_fixture <- function(d = contrasts_by_fixture()$data, ...) {
  model <- glm(vs ~ am, data = d, family = binomial)
  list(
    model = model,
    means = modelbased::estimate_means(model, by = "am", ...),
    contrasts = modelbased::estimate_contrasts(model, contrast = "am", ...)
  )
}


test_that("lighthouse plots draw probabilities and take the estimate column from `coef_name`", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  bf <- binomial_fixture()
  bcon <- bf$contrasts
  bmeans <- bf$means
  dp <- data_plot(bcon, bmeans)
  expect_equal(dp$geom_pointrange$y, bmeans$Probability, tolerance = 1e-8)
  expect_identical(attr(dp, "info")$ylab, "Probability")
  expect_lighthouses(
    dp$geom_polygon,
    bcon,
    bmeans,
    "am",
    y_name = "Probability"
  )
  expect_no_error(ggplot2::ggplot_build(plot(bcon, bmeans)))

  # means without attributes use the list of column names
  plain <- data.frame(
    am = bmeans$am,
    Probability = bmeans$Probability,
    CI_low = bmeans$CI_low,
    CI_high = bmeans$CI_high
  )
  expect_null(attr(plain, "coef_name", exact = TRUE))
  expect_equal(
    data_plot(bcon, plain)$geom_pointrange$y,
    bmeans$Probability,
    tolerance = 1e-8
  )

  rate <- plain
  names(rate)[2] <- "Rate"
  expect_equal(
    data_plot(bcon, rate)$geom_pointrange$y,
    rate$Rate,
    tolerance = 1e-8
  )

  # `coef_name` comes before the list, in which Median comes before Mean
  two <- data.frame(
    am = plain$am,
    Median = plain$Probability + 1,
    Mean = plain$Probability,
    CI_low = plain$CI_low,
    CI_high = plain$CI_high
  )
  attr(two, "coef_name") <- "Mean"
  expect_equal(
    data_plot(bcon, two)$geom_pointrange$y,
    two$Mean,
    tolerance = 1e-8
  )

  unknown <- plain
  names(unknown)[2] <- "Estimate"
  message <- error_text(plot(bcon, unknown))
  expect_match(message, "Probability", fixed = TRUE)
  expect_match(message, "Rate", fixed = TRUE)
  expect_match(message, "coef_name", fixed = TRUE)
})


test_that("lighthouse plots draw ratio contrasts and leave out ratios whose interval includes 0", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  fx <- contrasts_by_fixture()
  rc <- modelbased::estimate_contrasts(
    fx$model,
    contrast = "am",
    by = "cyl",
    comparison = ratio ~ pairwise
  )
  expect_true("Ratio" %in% names(rc))
  polygons <- data_plot(rc, fx$means)$geom_polygon
  expect_identical(polygon_rows_per_contrast(polygons), rep(3L, 3))
  expect_lighthouses(
    polygons,
    rc,
    fx$means,
    "am",
    geometry = "ratio",
    by = "cyl"
  )

  # the mean of a is near 0, so the ratios of b and c to a have intervals
  # that include 0
  set.seed(1)
  z <- data.frame(
    g = factor(rep(c("a", "b", "c"), each = 10)),
    y = c(rnorm(10, 0.1), rnorm(10, 2), rnorm(10, 3))
  )
  zm <- lm(y ~ g, data = z)
  zc <- modelbased::estimate_contrasts(
    zm,
    contrast = "g",
    comparison = ratio ~ pairwise
  )
  zmeans <- modelbased::estimate_means(zm, by = "g")
  includes_0 <- zc$CI_low <= 0 & zc$CI_high >= 0
  expect_identical(sum(includes_0), 2L)

  warnings <- testthat::capture_warnings({
    dp <- data_plot(zc, zmeans)
  })
  expect_length(warnings, 1)
  warning_text <- gsub("\\s+", " ", warnings)
  expect_match(warning_text, "ratio", fixed = TRUE)
  expect_match(warning_text, "includes 0", fixed = TRUE)
  expect_match(warning_text, "2 of 3", fixed = TRUE)
  expect_shape(dp$geom_polygon, nrow = 3L)
  expect_identical(unique(dp$geom_polygon$Level1), "c")
  expect_identical(unique(dp$geom_polygon$Level2), "b")
})


test_that("lighthouse plots draw back-transformed log contrasts as ratios", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  d <- contrasts_by_fixture()$data
  # `transform = FALSE` is not accepted, so the default is left out
  estimates <- function(model, transform = TRUE) {
    transform_arg <- if (transform) list(transform = TRUE)
    list(
      contrasts = do.call(
        modelbased::estimate_contrasts,
        c(list(model, contrast = "am"), transform_arg)
      ),
      means = do.call(
        modelbased::estimate_means,
        c(list(model, by = "am"), transform_arg)
      )
    )
  }
  expect_geometry <- function(est, geometry) {
    polygons <- data_plot(est$contrasts, est$means)$geom_polygon
    expect_identical(polygon_rows_per_contrast(polygons), 3L)
    expect_lighthouses(
      polygons,
      est$contrasts,
      est$means,
      "am",
      geometry = geometry
    )
  }

  lg <- lm(log(mpg) ~ am, data = d)
  log_case <- estimates(lg)
  expect_geometry(log_case, "ratio")
  expect_geometry(estimates(lm(log10(mpg) ~ am, data = d)), "ratio")
  expect_geometry(estimates(lm(log2(mpg) ~ am, data = d)), "ratio")
  expect_geometry(estimates(lm(log(mpg, base = 2) ~ am, data = d)), "ratio")
  expect_geometry(estimates(lm(mpg ~ am, data = d)), "difference")
  scaled <- estimates(lm(scale(mpg) ~ am, data = d))
  if (scale_is_identity()) {
    expect_geometry(scaled, "difference")
  } else {
    expect_match(
      error_text(plot(scaled$contrasts, scaled$means)),
      "unknown",
      fixed = TRUE
    )
  }
  expect_geometry(estimates(lg, transform = FALSE), "difference")

  sqrt_case <- estimates(lm(sqrt(mpg) ~ am, data = d))
  expect_match(
    error_text(plot(sqrt_case$contrasts, sqrt_case$means)),
    "sqrt",
    fixed = TRUE
  )
  shifted <- estimates(lm(I(mpg - 10) ~ am, data = d))
  expect_match(
    error_text(plot(shifted$contrasts, shifted$means)),
    "unknown",
    fixed = TRUE
  )

  # contrasts and means on different scales
  for (message in c(
    error_text(plot(
      log_case$contrasts,
      modelbased::estimate_means(lg, by = "am")
    )),
    error_text(plot(
      modelbased::estimate_contrasts(lg, contrast = "am"),
      log_case$means
    ))
  )) {
    expect_match(message, "`transform`", fixed = TRUE)
    expect_match(message, "estimated means", fixed = TRUE)
  }

  bf <- binomial_fixture()
  bcon_link <- modelbased::estimate_contrasts(
    bf$model,
    contrast = "am",
    predict = "link"
  )
  message <- error_text(plot(bcon_link, bf$means))
  expect_match(message, "`predict`", fixed = TRUE)
  expect_match(message, "estimated means", fixed = TRUE)
})


test_that("`show_data = TRUE` draws the raw data first, jittered within each facet", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  fx <- contrasts_by_fixture()
  d <- fx$data

  p <- plot(fx$contrasts, fx$means, show_data = TRUE)
  expect_s3_class(p$layers[[1]]$geom, "GeomPoint")
  expect_s3_class(p$layers[[1]]$position, "PositionJitter")
  expect_identical(p$layers[[1]]$position$height, 0)

  built <- ggplot2::ggplot_build(p)
  panels <- built$layout$layout
  points <- built$data[[1]]
  for (cyl in c("4", "6", "8")) {
    panel <- panels$PANEL[as.character(panels$cyl) == cyl]
    expect_length(panel, 1)
    y <- points$y[points$PANEL == panel]
    expect_length(y, c("4" = 11L, "6" = 7L, "8" = 14L)[[cyl]])
    expect_equal(sort(y), sort(d$mpg[d$cyl == cyl]), tolerance = 1e-8)
  }

  p_default <- plot(fx$contrasts, fx$means)
  expect_length(p_default$layers, 3)
  expect_s3_class(p_default$layers[[1]]$geom, "GeomBlank")
  expect_s3_class(p_default$layers[[2]]$geom, "GeomLightbeam")
  expect_s3_class(p_default$layers[[3]]$geom, "GeomPointrange")
})


test_that("`show_data = TRUE` puts joint contrasts' raw data at their combined levels", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  jf <- joint_contrasts_fixture(contrasts_by_fixture()$data)
  p <- plot(jf$contrasts, jf$means, show_data = TRUE)
  raw <- p$layers[[1]]$data
  expect_shape(raw, nrow = 32L)
  expect_identical(as.character(raw$x), paste(raw$am, raw$cyl, sep = ", "))
})


test_that("`show_data = TRUE` stops for a transformed response and a numeric `by`", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  d <- contrasts_by_fixture()$data
  model <- lm(log(mpg) ~ am, data = d)
  contrasts <- modelbased::estimate_contrasts(model, contrast = "am")
  means <- modelbased::estimate_means(model, by = "am")
  expect_error(plot(contrasts, means, show_data = TRUE), regexp = "transform")
  expect_no_error(plot(contrasts, means))

  model <- lm(Sepal.Width ~ Species * Petal.Length, data = iris)
  contrasts <- modelbased::estimate_contrasts(
    model,
    contrast = "Species",
    by = "Petal.Length"
  )
  means <- modelbased::estimate_means(model, by = c("Species", "Petal.Length"))
  expect_error(
    plot(contrasts, means, show_data = TRUE),
    regexp = "Petal.Length"
  )
  expect_error(plot(contrasts, means, show_data = TRUE), regexp = "numeric")
  expect_no_error(plot(contrasts, means))
})


test_that("`show_data = TRUE` draws a numeric `by` on the means' grid", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  # `cyl` stays numeric; modelbased estimates at its values 4, 6, and 8
  d_num <- mtcars
  d_num$am <- factor(d_num$am, labels = c("auto", "manual"))
  model <- lm(mpg ~ cyl * am, data = d_num)
  contrasts <- modelbased::estimate_contrasts(
    model,
    contrast = "am",
    by = "cyl"
  )
  means <- modelbased::estimate_means(model, by = c("cyl", "am"))
  p <- plot(contrasts, means, show_data = TRUE)
  built <- ggplot2::ggplot_build(p)
  expect_shape(built$layout$layout, nrow = 3L)
  panels <- built$layout$layout
  points <- built$data[[1]]
  for (cyl in c(4, 6, 8)) {
    panel <- panels$PANEL[panels$cyl == cyl]
    expect_equal(
      sort(points$y[points$PANEL == panel]),
      sort(d_num$mpg[d_num$cyl == cyl]),
      tolerance = 1e-8
    )
  }
})


test_that("`show_data = TRUE` stops when the contrasts or means are not on the scale of the raw data", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  d <- contrasts_by_fixture()$data
  plot_data <- function(model, ...) {
    contrast_est <- modelbased::estimate_contrasts(model, contrast = "am", ...)
    means <- modelbased::estimate_means(model, by = "am", ...)
    expect_no_error(plot(contrast_est, means))
    plot(contrast_est, means, show_data = TRUE)
  }

  # insight does not recognize this transformation
  expect_null(insight::find_transformation(lm(I(mpg - 10) ~ am, data = d)))
  expect_error(plot_data(lm(I(mpg - 10) ~ am, data = d)), regexp = "transform")
  # with `transform = TRUE`, the plot without `show_data` already stops
  shifted <- lm(I(mpg - 10) ~ am, data = d)
  expect_error(
    plot(
      modelbased::estimate_contrasts(
        shifted,
        contrast = "am",
        transform = TRUE
      ),
      modelbased::estimate_means(shifted, by = "am", transform = TRUE)
    ),
    regexp = "unknown"
  )
  # the means of scale(mpg) are not on the scale of the raw data, whether
  # insight reports scale() as the identity or as unknown
  expect_error(plot_data(lm(scale(mpg) ~ am, data = d)), regexp = "transform")
  # means on the link scale
  model <- glm(gear ~ am, data = d, family = poisson)
  expect_error(plot_data(model, predict = "link"), regexp = "predict")
  expect_no_error(plot_data(model))

  # contrasts and means estimated on different scales
  contrasts <- modelbased::estimate_contrasts(model, contrast = "am")
  means_link <- modelbased::estimate_means(model, by = "am", predict = "link")
  expect_match(
    error_text(plot(contrasts, means_link)),
    "the estimated means with `predict = \"link\"`",
    fixed = TRUE
  )
  # means in a data frame without the attributes are taken as estimated like
  # the contrasts
  means_plain <- data.frame(
    am = means_link$am,
    Mean = means_link$Mean,
    CI_low = means_link$CI_low,
    CI_high = means_link$CI_high
  )
  expect_null(attr(means_plain, "predict", exact = TRUE))
  expect_no_error(plot(contrasts, means_plain, show_data = TRUE))

  # back-transformed contrasts of a log response are ratios of the
  # back-transformed means; without `transform`, the contrasts and means of a
  # log response are on the log scale, which the raw data are not
  model <- lm(log(mpg) ~ am, data = d)
  contrasts <- modelbased::estimate_contrasts(
    model,
    contrast = "am",
    transform = TRUE
  )
  means <- modelbased::estimate_means(model, by = "am", transform = TRUE)
  expect_equal(
    contrasts$Difference,
    exp(stats::coef(model)[["ammanual"]]),
    tolerance = 1e-6
  )
  expect_equal(
    contrasts$Difference,
    means$Mean[means$am == "manual"] / means$Mean[means$am == "auto"],
    tolerance = 1e-6
  )
  # means in a data frame do not say whether they are back-transformed
  means_plain <- data.frame(
    am = means$am,
    Mean = means$Mean,
    CI_low = means$CI_low,
    CI_high = means$CI_high
  )
  expect_no_error(plot(contrasts, means_plain))
  expect_match(
    error_text(plot(contrasts, means_plain, show_data = TRUE)),
    "the means do not carry the `transform` attribute",
    fixed = TRUE
  )
  contrasts <- modelbased::estimate_contrasts(model, contrast = "am")
  means <- modelbased::estimate_means(model, by = "am")
  expect_no_error(plot(contrasts, means))
  expect_match(
    error_text(plot(contrasts, means, show_data = TRUE)),
    "transforms the response",
    fixed = TRUE
  )

  # with `transform = TRUE`, the plot without `show_data` already stops for
  # this response
  model <- lm(exp(mpg / 10) ~ am, data = d)
  expect_error(
    plot(
      modelbased::estimate_contrasts(model, contrast = "am", transform = TRUE),
      modelbased::estimate_means(model, by = "am", transform = TRUE)
    ),
    regexp = "`exp`",
    fixed = TRUE
  )
})


test_that("`show_data = TRUE` draws binary responses, ratio contrasts, and back-transformed log contrasts", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  d <- contrasts_by_fixture()$data
  raw_y <- function(contrasts, means) {
    plot(contrasts, means, show_data = TRUE)$layers[[1]]$data$y
  }

  bf <- binomial_fixture(d)
  expect_equal(raw_y(bf$contrasts, bf$means), d$vs, tolerance = 1e-8)

  # a two-level factor and a logical response are drawn as 0 and 1
  d$vsf <- factor(d$vs, labels = c("V", "S"))
  d$vsl <- d$vs == 1
  for (model in list(
    glm(vsf ~ am, data = d, family = binomial),
    glm(vsl ~ am, data = d, family = binomial)
  )) {
    expect_equal(
      raw_y(
        modelbased::estimate_contrasts(model, contrast = "am"),
        modelbased::estimate_means(model, by = "am")
      ),
      d$vs,
      tolerance = 1e-8
    )
  }

  # successes and failures in cbind() have no single column of raw data
  model <- glm(cbind(gear, carb) ~ am, data = d, family = binomial)
  message <- error_text(plot(
    modelbased::estimate_contrasts(model, contrast = "am"),
    modelbased::estimate_means(model, by = "am"),
    show_data = TRUE
  ))
  expect_match(message, "cbind", fixed = TRUE)
  expect_match(message, "binomial", fixed = TRUE)
  expect_no_match(message, "lack", fixed = TRUE)

  # ratio contrasts
  fx <- contrasts_by_fixture()
  rc <- modelbased::estimate_contrasts(
    fx$model,
    contrast = "am",
    by = "cyl",
    comparison = ratio ~ pairwise
  )
  p <- plot(rc, fx$means, show_data = TRUE)
  expect_equal(p$layers[[1]]$data$y, d$mpg, tolerance = 1e-8)
  expect_lighthouses(
    beam_polygons(p$layers[[layer_index(p, "GeomLightbeam")]]$data),
    rc,
    fx$means,
    "am",
    geometry = "ratio",
    by = "cyl"
  )

  # back-transformed contrasts of a log response
  lg <- lm(log(mpg) ~ am, data = d)
  expect_equal(
    raw_y(
      modelbased::estimate_contrasts(lg, contrast = "am", transform = TRUE),
      modelbased::estimate_means(lg, by = "am", transform = TRUE)
    ),
    d$mpg,
    tolerance = 1e-8
  )

  # inverse_link is a response scale
  bi <- binomial_fixture(d, predict = "inverse_link")
  p <- plot(bi$contrasts, bi$means, show_data = TRUE)
  expect_shape(p$layers[[1]]$data, nrow = 32L)
})


test_that("lighthouse plots draw emmeans contrasts of transformed responses as differences", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("emmeans")

  d <- contrasts_by_fixture()$data
  for (model in list(
    lm(log(mpg) ~ am, data = d),
    lm(sqrt(mpg) ~ am, data = d)
  )) {
    contrasts <- modelbased::estimate_contrasts(
      model,
      contrast = "am",
      backend = "emmeans"
    )
    means <- modelbased::estimate_means(model, by = "am", backend = "emmeans")
    # emmeans back-transforms by default and takes differences of the
    # back-transformed means
    expect_true(isTRUE(attr(contrasts, "transform", exact = TRUE)))
    expect_equal(
      contrasts$Difference,
      means$Mean[means$am == "manual"] - means$Mean[means$am == "auto"],
      tolerance = 1e-6
    )
    polygons <- data_plot(contrasts, means)$geom_polygon
    expect_identical(polygon_rows_per_contrast(polygons), 3L)
    expect_lighthouses(polygons, contrasts, means, "am")
  }
})


test_that("lighthouse plots stop for ratio contrasts with `transform = TRUE` and need the interval", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  d <- contrasts_by_fixture()$data
  lg <- lm(log(mpg) ~ am, data = d)
  contrasts <- modelbased::estimate_contrasts(
    lg,
    contrast = "am",
    comparison = ratio ~ pairwise,
    transform = TRUE
  )
  means <- modelbased::estimate_means(lg, by = "am", transform = TRUE)
  # the ratio is not the ratio of the back-transformed means
  expect_false(isTRUE(all.equal(
    contrasts$Ratio,
    means$Mean[means$am == "manual"] / means$Mean[means$am == "auto"],
    tolerance = 1e-3
  )))
  message <- error_text(plot(contrasts, means))
  expect_match(message, "ratio", fixed = TRUE)
  expect_match(message, "`transform = TRUE`", fixed = TRUE)

  fx <- contrasts_by_fixture()
  no_interval <- fx$contrasts
  no_interval$CI_low <- NULL
  expect_error(data_plot(no_interval, fx$means), regexp = "CI_low")
})


test_that("the `transform` check passes the identity and names `transform` functions", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("emmeans")

  d <- contrasts_by_fixture()$data
  model <- lm(mpg ~ am, data = d)
  means <- modelbased::estimate_means(model, by = "am")
  for (contrasts in list(
    modelbased::estimate_contrasts(model, contrast = "am", transform = TRUE),
    modelbased::estimate_contrasts(model, contrast = "am", backend = "emmeans")
  )) {
    expect_true(isTRUE(attr(contrasts, "transform", exact = TRUE)))
    expect_false(isTRUE(attr(means, "transform", exact = TRUE)))
    polygons <- data_plot(contrasts, means)$geom_polygon
    expect_lighthouses(polygons, contrasts, means, "am")
  }

  lg <- lm(log(mpg) ~ am, data = d)
  message <- error_text(plot(
    modelbased::estimate_contrasts(lg, contrast = "am", transform = exp),
    modelbased::estimate_means(lg, by = "am", transform = exp)
  ))
  expect_match(message, "a `transform` function", fixed = TRUE)
  expect_match(
    message,
    "the estimated means with `transform = TRUE`",
    fixed = TRUE
  )
  expect_no_match(message, "with the same `transform`", fixed = TRUE)

  # the message names what the means record
  message <- error_text(plot(
    modelbased::estimate_contrasts(lg, contrast = "am", transform = exp),
    modelbased::estimate_means(lg, by = "am")
  ))
  expect_match(
    message,
    "the estimated means with `transform = FALSE`",
    fixed = TRUE
  )
})


test_that("`show_data = TRUE` accepts only the log of the response column itself", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  d <- contrasts_by_fixture()$data
  models <- list(lm(log(mpg / 10) ~ am, data = d))
  # for an unknown transformation, the plot without `show_data` already stops
  if (scale_is_identity()) {
    models <- c(models, list(lm(scale(mpg) ~ am, data = d)))
  }
  for (model in models) {
    contrasts <- modelbased::estimate_contrasts(
      model,
      contrast = "am",
      transform = TRUE
    )
    means <- modelbased::estimate_means(model, by = "am", transform = TRUE)
    expect_no_error(plot(contrasts, means))
    expect_match(
      error_text(plot(contrasts, means, show_data = TRUE)),
      "transforms the response",
      fixed = TRUE
    )
  }
  # the back-transformed means of log(mpg / 10) are on the scale of mpg / 10
  means <- modelbased::estimate_means(
    lm(log(mpg / 10) ~ am, data = d),
    by = "am",
    transform = TRUE
  )
  expect_lt(max(means$Mean), 3)
  expect_gt(min(d$mpg), 10)

  # emmeans draws other transformed responses, but not with the raw data
  skip_if_not_installed("emmeans")
  model <- lm(sqrt(mpg) ~ am, data = d)
  contrasts <- modelbased::estimate_contrasts(
    model,
    contrast = "am",
    backend = "emmeans"
  )
  means <- modelbased::estimate_means(model, by = "am", backend = "emmeans")
  expect_no_error(plot(contrasts, means))
  expect_match(
    error_text(plot(contrasts, means, show_data = TRUE)),
    "transforms the response",
    fixed = TRUE
  )

  # a namespaced call is not taken for the log of the response
  expect_true(.is_log_of("log(mpg)", "mpg"))
  expect_false(.is_log_of("base::log(mpg)", "mpg"))

  # the base of a log is found with or without spaces
  expect_true(.is_log_transformation("log(x,base=2)"))
  expect_true(.is_log_transformation("log(x, base = 2)"))
  expect_false(.is_log_transformation("sqrt"))
})


test_that("`show_data = TRUE` stops for data values the means lack", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  model <- lm(Sepal.Width ~ Species, data = iris)
  contrasts <- modelbased::estimate_contrasts(
    model,
    contrast = "Species=c('setosa','virginica')"
  )
  means <- modelbased::estimate_means(
    model,
    by = "Species=c('setosa','virginica')"
  )
  expect_no_error(plot(contrasts, means))
  expect_error(plot(contrasts, means, show_data = TRUE), regexp = "versicolor")
  expect_error(plot(contrasts, means, show_data = TRUE), regexp = "Species")

  d <- mtcars
  d$am <- factor(d$am, labels = c("auto", "manual"))
  model <- lm(mpg ~ am * wt, data = d)
  contrasts <- modelbased::estimate_contrasts(
    model,
    contrast = "am",
    by = "wt=c(2,3)"
  )
  means <- modelbased::estimate_means(model, by = c("am", "wt=c(2,3)"))
  expect_error(plot(contrasts, means, show_data = TRUE), regexp = "wt")
  expect_error(plot(contrasts, means, show_data = TRUE), regexp = "numeric")
})


test_that("`show_data` must be TRUE or FALSE and needs the contrasts with their model", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  fx <- contrasts_by_fixture()
  for (value in list("yes", NA, c(TRUE, FALSE), 1)) {
    expect_error(
      plot(fx$contrasts, fx$means, show_data = value),
      regexp = "`show_data` must be"
    )
  }

  dp <- data_plot(fx$contrasts, fx$means)
  expect_error(plot(dp, show_data = TRUE), regexp = "estimate_contrasts")
  expect_length(plot(dp)$layers, 3)

  no_model <- fx$contrasts
  attr(no_model, "model") <- NULL
  expect_error(
    plot(no_model, fx$means, show_data = TRUE),
    regexp = "the contrasts do not carry it"
  )

  no_response <- fx$contrasts
  attr(no_response, "response") <- "not_a_column"
  expect_error(
    plot(no_response, fx$means, show_data = TRUE),
    regexp = "not_a_column"
  )

  no_predict <- fx$contrasts
  attr(no_predict, "predict") <- NULL
  expect_error(
    plot(no_predict, fx$means, show_data = TRUE),
    regexp = "do not say which `predict`",
    fixed = TRUE
  )
})


test_that("`show_data = TRUE` stops for joint levels the means lack", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  jf <- joint_contrasts_fixture(contrasts_by_fixture()$data)
  partial_means <- as.data.frame(jf$means)[-1, ]
  # each level of am and of cyl is still in the means, but not "auto, 4"
  first_row <- as.data.frame(jf$means)[1, ]
  expect_identical(
    c(as.character(first_row$am), as.character(first_row$cyl)),
    c("auto", "4")
  )
  expect_true("auto" %in% as.character(partial_means$am))
  expect_true("4" %in% as.character(partial_means$cyl))
  expect_error(
    suppressWarnings(plot(jf$contrasts, partial_means, show_data = TRUE)),
    regexp = "combination of levels"
  )
  expect_error(
    suppressWarnings(plot(jf$contrasts, partial_means, show_data = TRUE)),
    regexp = "auto, 4"
  )
})


test_that("`show_data = TRUE` stops for combinations of `by` levels the means lack", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  d <- contrasts_by_fixture()$data
  d$vs <- factor(d$vs)
  model <- lm(mpg ~ cyl * am + vs, data = d)
  contrasts <- modelbased::estimate_contrasts(
    model,
    contrast = "am",
    by = c("cyl", "vs")
  )
  means <- as.data.frame(
    modelbased::estimate_means(model, by = c("cyl", "vs", "am"))
  )
  partial_means <- means[!(means$cyl == "4" & means$vs == "1"), ]
  # each level of cyl and of vs is still in the means, and the data have the
  # dropped combination
  expect_true("4" %in% as.character(partial_means$cyl))
  expect_true("1" %in% as.character(partial_means$vs))
  expect_gt(sum(d$cyl == "4" & d$vs == "1"), 0)
  expect_error(
    suppressWarnings(plot(contrasts, partial_means, show_data = TRUE)),
    regexp = "combination of levels of am, cyl, vs"
  )
  expect_no_error(plot(contrasts, means, show_data = TRUE))

  # a combination of the contrasted variable and `by`
  fx <- contrasts_by_fixture()
  partial_means <- as.data.frame(fx$means)
  partial_means <- partial_means[
    !(partial_means$cyl == "4" & partial_means$am == "auto"),
  ]
  expect_true("auto" %in% as.character(partial_means$am))
  expect_true("4" %in% as.character(partial_means$cyl))
  expect_error(
    suppressWarnings(plot(fx$contrasts, partial_means, show_data = TRUE)),
    regexp = "the means lack auto, 4"
  )
})


test_that("`show_data = TRUE` matches integer data to double means", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  set.seed(2)
  d <- data.frame(
    y = rnorm(60),
    g = factor(rep(c("a", "b"), 30)),
    size = rep(c(100000L, 200000L, 300000L), each = 20)
  )
  model <- lm(y ~ g * size, data = d)
  contrasts <- modelbased::estimate_contrasts(
    model,
    contrast = "g",
    by = "size=c(100000,200000,300000)"
  )
  means <- modelbased::estimate_means(
    model,
    by = c("g", "size=c(100000,200000,300000)")
  )
  # the data print 100000 and the means print 1e+05
  expect_type(d$size, "integer")
  expect_type(means$size, "double")
  expect_false(as.character(d$size[1]) %in% as.character(means$size))

  built <- ggplot2::ggplot_build(plot(contrasts, means, show_data = TRUE))
  panels <- built$layout$layout
  points <- built$data[[1]]
  expect_shape(panels, nrow = 3L)
  for (size in c(100000, 200000, 300000)) {
    panel <- panels$PANEL[panels$size == size]
    expect_length(panel, 1)
    expect_equal(
      sort(points$y[points$PANEL == panel]),
      sort(d$y[d$size == size]),
      tolerance = 1e-8
    )
  }
})


test_that("`show_data = TRUE` stops when the response cannot be checked", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  fx <- contrasts_by_fixture()
  no_response <- fx$contrasts
  attr(no_response, "response") <- NULL
  expect_error(
    plot(no_response, fx$means, show_data = TRUE),
    regexp = "needs the name of the response"
  )

  local_mocked_bindings(
    find_terms = function(...) stop("no terms", call. = FALSE),
    .package = "insight"
  )
  expect_error(
    plot(fx$contrasts, fx$means, show_data = TRUE),
    regexp = "its response term could not be found"
  )
})


test_that("`show_data = TRUE` keeps `by` variables named like plot columns", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  s <- contrasts_factorial_data()
  s <- data.frame(a = s$a, x = s$b, y = s$f, out = s$y)
  model <- lm(out ~ a * x * y, data = s)

  for (by in c("x", "y")) {
    contrasts <- modelbased::estimate_contrasts(model, contrast = "a", by = by)
    means <- modelbased::estimate_means(model, by = c("a", by))
    built <- ggplot2::ggplot_build(plot(contrasts, means, show_data = TRUE))
    panels <- built$layout$layout
    points <- built$data[[1]]
    expect_shape(panels, nrow = 2L)
    for (level in levels(s[[by]])) {
      panel <- panels$PANEL[as.character(panels[[paste0(".by_", by)]]) == level]
      expect_length(panel, 1)
      expect_equal(
        sort(points$y[points$PANEL == panel]),
        sort(s$out[s[[by]] == level]),
        tolerance = 1e-8
      )
    }
  }
})


# an ordinal (polr) and a multinomial (mblogit) model, each with a
# three-level response and a three-level predictor
ordinal_fixtures <- function() {
  polr_model <- MASS::polr(Sat ~ Infl, weights = Freq, data = MASS::housing)
  cells <- expand.grid(
    y = c("lo", "mid", "hi"),
    g = c("a", "b", "c"),
    stringsAsFactors = FALSE
  )
  cells$n <- c(10, 6, 4, 5, 9, 6, 3, 7, 10)
  d <- cells[rep(seq_len(nrow(cells)), cells$n), c("y", "g")]
  d$y <- factor(d$y, levels = c("lo", "mid", "hi"))
  d$g <- factor(d$g)
  mblogit_model <- mclogit::mblogit(y ~ g, data = d, trace = FALSE)
  list(
    polr = list(
      x_name = "Infl",
      means = suppressMessages(
        modelbased::estimate_means(polr_model, by = "Infl")
      ),
      contrasts = suppressMessages(
        modelbased::estimate_contrasts(polr_model, contrast = "Infl")
      )
    ),
    mblogit = list(
      x_name = "g",
      means = modelbased::estimate_means(mblogit_model, by = "g"),
      contrasts = modelbased::estimate_contrasts(mblogit_model, contrast = "g")
    )
  )
}

# the contrasts within one response category, with that category as a
# `Response` column
within_category <- function(contrasts) {
  contrasts <- as.data.frame(contrasts)
  within <- contrasts[
    as.character(contrasts$Response1) == as.character(contrasts$Response2),
  ]
  within$Response <- within$Response1
  within
}


test_that("lighthouse plots of ordinal and multinomial models get one panel per response category", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("MASS")
  skip_if_not_installed("mclogit")

  for (fx in ordinal_fixtures()) {
    categories <- levels(fx$means$Response)
    expect_length(categories, 3L)
    within <- within_category(fx$contrasts)
    expect_identical(nrow(fx$contrasts), 36L)
    expect_identical(nrow(within), 9L)

    expect_no_warning({
      dp <- data_plot(fx$contrasts, fx$means)
    })
    polygons <- dp$geom_polygon
    expect_identical(polygon_rows_per_contrast(polygons), rep(3L, 9))
    expect_identical(
      sort(unique(as.character(polygons$Level1))),
      sort(unique(as.character(within$Level1)))
    )
    rownames(within) <- NULL
    expect_lighthouses(
      polygons,
      within,
      as.data.frame(fx$means),
      fx$x_name,
      y_name = "Probability",
      by = "Response"
    )

    expect_no_warning({
      p <- plot(fx$contrasts, fx$means)
    })
    layout <- ggplot2::ggplot_build(p)$layout$layout
    expect_identical(as.character(layout$Response), categories)
  }
})


test_that("ordinal lighthouse plots with `by` get one panel per category and `by` level", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("MASS")

  model <- MASS::polr(
    Sat ~ Infl + Type,
    weights = Freq,
    data = MASS::housing
  )
  contrasts <- suppressMessages(
    modelbased::estimate_contrasts(model, contrast = "Infl", by = "Type")
  )
  means <- suppressMessages(
    modelbased::estimate_means(model, by = c("Infl", "Type"))
  )
  expect_no_warning({
    p <- plot(contrasts, means)
  })
  layout <- ggplot2::ggplot_build(p)$layout$layout
  expect_identical(nrow(layout), 12L)
  expect_identical(
    sort(paste(layout$Response, layout$Type)),
    sort(as.vector(outer(
      levels(means$Response),
      levels(means$Type),
      paste
    )))
  )
  polygons <- data_plot(contrasts, means)$geom_polygon
  expect_identical(polygon_rows_per_contrast(polygons), rep(3L, 36))
})


test_that("`show_data = TRUE` stops for ordinal and multinomial contrasts", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("MASS")
  skip_if_not_installed("mclogit")

  for (fx in ordinal_fixtures()) {
    message <- error_text(plot(fx$contrasts, fx$means, show_data = TRUE))
    expect_match(message, "ordinal or multinomial", fixed = TRUE)
    expect_match(message, "`show_data = TRUE`", fixed = TRUE)
  }
})


test_that("lighthouse plots draw Bayesian ratio contrasts as ratios", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("rstanarm")

  d <- mtcars
  d$cyl <- factor(d$cyl)
  model <- suppressWarnings(rstanarm::stan_glm(
    mpg ~ cyl,
    data = d,
    refresh = 0,
    chains = 1,
    iter = 500,
    seed = 1
  ))
  means <- modelbased::estimate_means(model, by = "cyl")
  ratios <- modelbased::estimate_contrasts(
    model,
    contrast = "cyl",
    comparison = ratio ~ pairwise
  )
  # the ratios are in the `Median` column, and only the `comparison`
  # attribute names them
  expect_false("Ratio" %in% names(ratios))
  expect_true("Median" %in% names(ratios))
  polygons <- data_plot(ratios, means)$geom_polygon
  expect_identical(polygon_rows_per_contrast(polygons), rep(3L, 3))
  expect_lighthouses(
    polygons,
    ratios,
    means,
    "cyl",
    y_name = "Median",
    geometry = "ratio"
  )

  differences <- modelbased::estimate_contrasts(
    model,
    contrast = "cyl",
    comparison = ~pairwise
  )
  polygons <- data_plot(differences, means)$geom_polygon
  expect_lighthouses(polygons, differences, means, "cyl", y_name = "Median")
})


test_that("lighthouse plots draw link-scale pairs from the marginaleffects and emmeans backends", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("emmeans")

  d <- mtcars
  d$cyl <- factor(d$cyl, labels = c("four", "six", "eight"))
  estimates <- function(model, backend, predict) {
    list(
      means = modelbased::estimate_means(
        model,
        by = "cyl",
        backend = backend,
        predict = predict
      ),
      contrasts = modelbased::estimate_contrasts(
        model,
        contrast = "cyl",
        backend = backend,
        predict = predict
      )
    )
  }
  lighthouse_y <- function(contrasts, means) {
    polygons <- data_plot(contrasts, means)$geom_polygon
    polygons <- polygons[order(polygons$Level1, polygons$Level2, polygons$y), ]
    polygons$y
  }

  logit <- glm(am ~ cyl, data = d, family = binomial)
  mfx <- estimates(logit, "marginaleffects", "link")
  emm <- estimates(logit, "emmeans", "link")
  # emmeans records `predict = "none"` for the link scale
  expect_identical(attr(emm$means, "predict", exact = TRUE), "none")
  expect_identical(attr(mfx$means, "predict", exact = TRUE), "link")
  expected <- lighthouse_y(mfx$contrasts, mfx$means)
  expect_equal(
    lighthouse_y(mfx$contrasts, emm$means),
    expected,
    tolerance = 1e-6
  )
  expect_equal(
    lighthouse_y(emm$contrasts, mfx$means),
    expected,
    tolerance = 1e-6
  )

  # with an identity link, the link scale is the response scale
  linear <- lm(mpg ~ cyl, data = d)
  emm_linear <- estimates(linear, "emmeans", "link")
  mfx_contrasts <- modelbased::estimate_contrasts(linear, contrast = "cyl")
  expect_identical(attr(mfx_contrasts, "predict", exact = TRUE), "response")
  expect_no_error(data_plot(mfx_contrasts, emm_linear$means))

  # response-scale contrasts and link-scale means stop
  response_contrasts <- modelbased::estimate_contrasts(
    logit,
    contrast = "cyl",
    predict = "response"
  )
  message <- error_text(plot(response_contrasts, emm$means))
  expect_match(message, "`predict = \"response\"`", fixed = TRUE)
  expect_match(message, "`predict = \"none\"`", fixed = TRUE)
  expect_match(message, "same scale", fixed = TRUE)
})


test_that("lighthouse plots match the labels of emmeans contrasts to the means", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("emmeans")

  d <- mtcars
  # the x positions and heights of each lighthouse, which do not depend on
  # the names of the levels
  lighthouses <- function(labels, joint = FALSE) {
    d$lvl <- factor(d$cyl, labels = labels)
    d$am <- factor(d$am, labels = c("auto", "manual"))
    contrast <- if (joint) c("am", "lvl") else "lvl"
    model <- stats::lm(
      if (joint) mpg ~ am * lvl else mpg ~ lvl,
      data = d
    )
    beams <- .lightbeams(
      data_plot(
        modelbased::estimate_contrasts(
          model,
          contrast = contrast,
          backend = "emmeans"
        ),
        modelbased::estimate_means(model, by = contrast, backend = "emmeans")
      )$geom_polygon
    )
    beams$x <- as.integer(beams$x)
    beams$xend <- as.integer(beams$xend)
    beams <- beams[order(beams$x, beams$xend), ]
    as.list(beams[c("x", "xend", "y", "ymin", "ymax")])
  }

  words <- c("four", "six", "eight")
  expect_equal(
    lighthouses(c("4", "6", "8")),
    lighthouses(words),
    tolerance = 1e-8
  )
  # "(lvl-1)": parentheses around a level with a minus sign
  expect_equal(
    lighthouses(c("-1", "0", "1")),
    lighthouses(words),
    tolerance = 1e-8
  )
  # "auto lvl6": a space between the levels of a joint contrast
  expect_equal(
    lighthouses(c("4", "6", "8"), joint = TRUE),
    lighthouses(words, joint = TRUE),
    tolerance = 1e-8
  )
  expect_length(lighthouses(words, joint = TRUE)$x, 15L)
  # "(auto lvl-1)": parentheses around the whole label
  expect_equal(
    lighthouses(c("-1", "0", "1"), joint = TRUE),
    lighthouses(words, joint = TRUE),
    tolerance = 1e-8
  )

  # one level that is no number: emmeans adds no variable name
  expect_equal(
    lighthouses(c("4", "six", "8")),
    lighthouses(words),
    tolerance = 1e-8
  )

  # the label "a b c" of a joint contrast fits two rows of the means, so
  # these contrasts are not drawn
  contrasts <- data.frame(
    Level1 = c("a b c", "d e"),
    Level2 = c("d e", "f g"),
    Difference = 1,
    CI_low = 0,
    CI_high = 2
  )
  attr(contrasts, "contrast") <- c("v1", "v2")
  attr(contrasts, "backend") <- "emmeans"
  means <- data.frame(
    v1 = c("a b", "a", "d", "f"),
    v2 = c("c", "b c", "e", "g"),
    Mean = 1:4,
    CI_low = 0:3,
    CI_high = 2:5
  )
  expect_warning(
    polygons <- .data_plot_estimate_contrasts(contrasts, means)$geom_polygon,
    "1 of 2 contrasts are not drawn"
  )
  expect_identical(unique(polygons$Level1), "d, e")
  expect_identical(unique(polygons$Level2), "f, g")
})


test_that("lighthouse plots draw ratio contrasts with `transform = TRUE` of an untransformed response", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  d <- mtcars
  d$cyl <- factor(d$cyl)
  lighthouse_y <- function(model, ...) {
    contrasts <- modelbased::estimate_contrasts(
      model,
      contrast = "cyl",
      comparison = ratio ~ pairwise,
      ...
    )
    means <- modelbased::estimate_means(model, by = "cyl", ...)
    polygons <- data_plot(contrasts, means)$geom_polygon
    polygons <- polygons[order(polygons$Level1, polygons$Level2, polygons$y), ]
    polygons$y
  }

  linear <- lm(mpg ~ cyl, data = d)
  expected <- lighthouse_y(linear)
  expect_length(expected, 9L)
  expect_equal(
    lighthouse_y(linear, transform = TRUE),
    expected,
    tolerance = 1e-8
  )

  logged <- lm(log(mpg) ~ cyl, data = d)
  message <- error_text(lighthouse_y(logged, transform = TRUE))
  expect_match(message, "ratio contrasts", fixed = TRUE)
  expect_match(message, "`transform = TRUE`", fixed = TRUE)
})


test_that("lighthouse plots of back-transformed contrasts draw a geometry the estimates match, or stop", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  d <- mtcars
  d$cyl <- factor(d$cyl)
  geometric_means <- tapply(d$mpg, d$cyl, function(v) exp(mean(log(v))))
  expected <- c(
    "mpg" = "difference",
    "scale(mpg)" = if (scale_is_identity()) "difference" else "stop",
    "log(mpg)" = "ratio",
    "log2(mpg)" = "ratio",
    "log10(mpg)" = "ratio",
    "log(mpg, base = 2)" = "ratio",
    "I(mpg / 2)" = "stop",
    "sqrt(mpg)" = "stop"
  )

  for (response in names(expected)) {
    model <- lm(as.formula(paste(response, "~ cyl")), data = d)
    contrasts <- modelbased::estimate_contrasts(
      model,
      contrast = "cyl",
      transform = TRUE
    )
    means <- modelbased::estimate_means(model, by = "cyl", transform = TRUE)

    if (expected[[response]] == "stop") {
      message <- error_text(data_plot(contrasts, means))
      expect_match(message, "`transform`", fixed = TRUE)
      next
    }

    polygons <- data_plot(contrasts, means)$geom_polygon
    expect_identical(polygon_rows_per_contrast(polygons), rep(3L, 3))
    expect_lighthouses(
      polygons,
      contrasts,
      means,
      "cyl",
      geometry = expected[[response]]
    )

    # the estimates of the contrasts match the means on both sides
    estimate <- if ("Ratio" %in% names(contrasts)) {
      contrasts$Ratio
    } else {
      contrasts$Difference
    }
    mean_of <- setNames(means$Mean, as.character(means$cyl))
    mean1 <- unname(mean_of[as.character(contrasts$Level1)])
    mean2 <- unname(mean_of[as.character(contrasts$Level2)])
    implied <- if (expected[[response]] == "ratio") {
      mean1 / estimate
    } else {
      mean1 - estimate
    }
    expect_lt(max(abs(implied - mean2)), 1e-6)

    # back-transformed means of a log response are geometric means
    if (expected[[response]] == "ratio") {
      expect_lt(
        max(abs(mean_of[names(geometric_means)] - geometric_means)),
        1e-6
      )
    }
  }
})


test_that("link-scale estimates count as the response scale only without a transformation or zero-inflation", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("emmeans")
  skip_if_not_installed("glmmTMB")

  d <- mtcars
  d$cyl <- factor(d$cyl, labels = c("four", "six", "eight"))
  expect_predict_error <- function(contrasts, means) {
    message <- error_text(data_plot(contrasts, means))
    expect_match(
      message,
      "Lighthouse plots need both on the same scale",
      fixed = TRUE
    )
    expect_match(message, "`predict", fixed = TRUE)
  }

  # emmeans link-scale estimates of a log response stay on the log scale
  logged <- lm(log(mpg) ~ cyl, data = d)
  link_means <- modelbased::estimate_means(
    logged,
    by = "cyl",
    backend = "emmeans",
    predict = "link"
  )
  expect_lt(max(link_means$Mean), 4)
  expect_predict_error(
    modelbased::estimate_contrasts(logged, contrast = "cyl", transform = TRUE),
    link_means
  )
  expect_predict_error(
    modelbased::estimate_contrasts(
      logged,
      contrast = "cyl",
      backend = "emmeans",
      predict = "link"
    ),
    modelbased::estimate_means(logged, by = "cyl", transform = TRUE)
  )

  # with zero-inflation, the response scale is not the link scale
  d$y <- d$mpg
  d$y[c(1, 5, 9, 13, 20, 25, 30)] <- 0
  inflated <- suppressWarnings(glmmTMB::glmmTMB(
    y ~ cyl,
    ziformula = ~1,
    family = gaussian,
    data = d
  ))
  expect_predict_error(
    modelbased::estimate_contrasts(
      inflated,
      contrast = "cyl",
      predict = "link"
    ),
    modelbased::estimate_means(inflated, by = "cyl", predict = "response")
  )
})


test_that("`show_data = TRUE` names ordinal contrasts before it needs the model", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("MASS")

  fx <- ordinal_fixtures()$polr
  without_model <- fx$contrasts
  attr(without_model, "model") <- NULL
  message <- error_text(plot(without_model, fx$means, show_data = TRUE))
  expect_match(message, "ordinal or multinomial", fixed = TRUE)
})


test_that("lighthouse plots show only the `by` levels that the contrasts have", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  d <- contrasts_by_fixture()$data
  model <- lm(mpg ~ cyl * am, data = d)
  contrasts <- modelbased::estimate_contrasts(
    model,
    contrast = "am",
    by = "cyl='4'"
  )
  means <- modelbased::estimate_means(model, by = c("cyl", "am"))
  expect_setequal(as.character(means$cyl), c("4", "6", "8"))

  expect_no_warning({
    dp <- data_plot(contrasts, means)
  })
  expect_identical(unique(as.character(dp$geom_pointrange$cyl)), "4")
  expect_identical(nrow(dp$geom_pointrange), 2L)
  expect_no_warning({
    p <- plot(contrasts, means)
  })
  layout <- ggplot2::ggplot_build(p)$layout$layout
  expect_identical(as.character(layout$cyl), "4")

  # two `by` variables, one of them restricted
  d$vs <- factor(d$vs, labels = c("V", "S"))
  model2 <- lm(mpg ~ cyl * am * vs, data = d)
  contrasts2 <- modelbased::estimate_contrasts(
    model2,
    contrast = "am",
    by = c("cyl='4'", "vs")
  )
  means2 <- modelbased::estimate_means(model2, by = c("cyl", "am", "vs"))
  layout2 <- ggplot2::ggplot_build(plot(contrasts2, means2))$layout$layout
  expect_identical(nrow(layout2), 2L)
  expect_identical(unique(as.character(layout2$cyl)), "4")
  expect_setequal(as.character(layout2$vs), c("V", "S"))
})


test_that("`show_data = TRUE` draws raw points only for the `by` levels of the contrasts", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  d <- contrasts_by_fixture()$data
  model <- lm(mpg ~ cyl * am, data = d)
  contrasts <- modelbased::estimate_contrasts(
    model,
    contrast = "am",
    by = "cyl='4'"
  )
  n_4 <- sum(d$cyl == "4")
  expect_identical(n_4, 11L)
  for (means in list(
    modelbased::estimate_means(model, by = c("cyl", "am")),
    modelbased::estimate_means(model, by = c("cyl='4'", "am"))
  )) {
    expect_no_warning({
      p <- plot(contrasts, means, show_data = TRUE)
    })
    points <- ggplot2::ggplot_build(p)$data[[1]]
    expect_identical(nrow(points), n_4)
    expect_identical(unique(as.integer(points$PANEL)), 1L)
  }

  # a numeric `by` keeps the error that the means lack data values
  numeric_model <- lm(mpg ~ wt * am, data = d)
  numeric_contrasts <- modelbased::estimate_contrasts(
    numeric_model,
    contrast = "am",
    by = "wt=c(2,3)"
  )
  numeric_means <- modelbased::estimate_means(
    numeric_model,
    by = c("am", "wt=c(2,3)")
  )
  message <- error_text(
    plot(numeric_contrasts, numeric_means, show_data = TRUE)
  )
  expect_match(message, "wt is numeric", fixed = TRUE)
})


x_is_discrete <- function(p) {
  ggplot2::ggplot_build(p)$layout$panel_scales_x[[1]]$is_discrete()
}

test_that("a numeric contrast variable with uneven values gets a continuous x axis", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  model <- lm(mpg ~ wt, data = mtcars)
  contrasts <- modelbased::estimate_contrasts(
    model,
    contrast = "wt=c(2,2.5,4)"
  )
  means <- modelbased::estimate_means(model, by = "wt=c(2,2.5,4)")
  dp <- data_plot(contrasts, means)
  expect_type(dp$geom_pointrange$x, "double")
  expect_identical(sort(dp$geom_pointrange$x), c(2, 2.5, 4))
  expect_type(dp$geom_polygon$x, "double")
  expect_identical(sort(unique(dp$geom_polygon$x)), c(2, 2.5, 4))
  expect_lighthouses(dp$geom_polygon, contrasts, means, "wt")
  p <- plot(contrasts, means)
  expect_false(x_is_discrete(p))
  expect_equal(
    ggplot2::ggplot_build(p)$layout$panel_params[[1]]$x$breaks,
    c(2, 2.5, 4),
    ignore_attr = TRUE
  )

  # evenly spaced values, or only two, keep the discrete axis
  cyl_model <- lm(mpg ~ cyl, data = mtcars)
  cyl_plot <- plot(
    suppressMessages(modelbased::estimate_contrasts(
      cyl_model,
      contrast = "cyl"
    )),
    suppressMessages(modelbased::estimate_means(cyl_model, by = "cyl"))
  )
  expect_true(x_is_discrete(cyl_plot))
  tenths <- mtcars
  tenths$z <- tenths$wt / 10
  z_model <- lm(mpg ~ z, data = tenths)
  z_means <- modelbased::estimate_means(z_model, by = "z=c(0.1,0.2,0.3)")
  expect_type(z_means$z, "double")
  expect_true(x_is_discrete(plot(
    modelbased::estimate_contrasts(z_model, contrast = "z=c(0.1,0.2,0.3)"),
    z_means
  )))
  expect_true(x_is_discrete(plot(
    modelbased::estimate_contrasts(model, contrast = "wt=c(2,4)"),
    modelbased::estimate_means(model, by = "wt=c(2,4)")
  )))

  # with `by`, each panel keeps the numeric x values
  d <- contrasts_by_fixture()$data
  by_model <- lm(mpg ~ wt * am, data = d)
  by_contrasts <- modelbased::estimate_contrasts(
    by_model,
    contrast = "wt=c(2,2.5,4)",
    by = "am"
  )
  by_means <- modelbased::estimate_means(
    by_model,
    by = c("wt=c(2,2.5,4)", "am")
  )
  p <- plot(by_contrasts, by_means)
  built <- ggplot2::ggplot_build(p)
  expect_identical(nrow(built$layout$layout), 2L)
  pointranges <- built$data[[layer_index(p, "GeomPointrange")]]
  for (panel in c("1", "2")) {
    expect_identical(
      sort(pointranges$x[pointranges$PANEL == panel]),
      c(2, 2.5, 4)
    )
  }

  # joint contrasts with a numeric variable keep the discrete axis
  joint <- modelbased::estimate_contrasts(
    by_model,
    contrast = c("am", "wt=c(2,4)")
  )
  joint_means <- modelbased::estimate_means(by_model, by = c("am", "wt=c(2,4)"))
  joint_dp <- data_plot(joint, joint_means)
  expect_s3_class(joint_dp$geom_pointrange$x, "factor")
  expect_true(x_is_discrete(plot(joint, joint_means)))
})


test_that("`show_data = TRUE` puts raw points at a numeric contrast variable", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  model <- lm(mpg ~ carb, data = mtcars)
  values <- c(1, 2, 3, 4, 6, 8)
  contrasts <- modelbased::estimate_contrasts(
    model,
    contrast = "carb=c(1,2,3,4,6,8)"
  )
  means <- modelbased::estimate_means(model, by = "carb=c(1,2,3,4,6,8)")
  expect_type(means$carb, "double")
  set.seed(1)
  p <- plot(contrasts, means, show_data = TRUE)
  expect_false(x_is_discrete(p))
  points <- ggplot2::ggplot_build(p)$data[[1]]
  expect_identical(nrow(points), nrow(mtcars))
  nearest <- values[vapply(
    points$x,
    function(x) which.min(abs(values - x)),
    integer(1)
  )]
  expect_identical(nearest, as.numeric(mtcars$carb))
  expect_gt(length(unique(points$x)), length(values))
})


test_that("joint contrasts of three variables show one level per line", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  d <- contrasts_by_fixture()$data
  d$vs <- factor(d$vs, labels = c("V", "S"))
  d$gear <- factor(d$gear)
  model <- lm(mpg ~ am * vs * gear, data = d)
  contrasts <- modelbased::estimate_contrasts(
    model,
    contrast = c("am", "vs", "gear")
  )
  means <- modelbased::estimate_means(model, by = c("am", "vs", "gear"))
  expect_identical(nrow(contrasts), 66L)

  expect_no_warning({
    dp <- data_plot(contrasts, means)
  })
  expect_identical(polygon_rows_per_contrast(dp$geom_polygon), rep(3L, 66))
  expect_no_warning({
    p <- plot(contrasts, means)
  })
  labels <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]$x$get_labels()
  expect_identical(labels[1:2], c("auto\nV\n3", "auto\nV\n4"))
  expect_length(labels, 12L)
  expect_false(any(grepl(", ", labels, fixed = TRUE)))

  expect_no_warning({
    p_data <- plot(contrasts, means, show_data = TRUE)
  })
  built <- ggplot2::ggplot_build(p_data)
  expect_identical(nrow(built$data[[1]]), nrow(d))
  expect_identical(
    built$layout$panel_params[[1]]$x$get_labels(),
    labels
  )

  # two variables keep the "auto, 4" form
  fx <- contrasts_by_fixture()
  joint <- modelbased::estimate_contrasts(fx$model, contrast = c("am", "cyl"))
  two_labels <- ggplot2::ggplot_build(
    plot(joint, fx$means)
  )$layout$panel_params[[1]]$x$get_labels()
  expect_true("auto, 4" %in% two_labels)
})


# the text of the facet strips, in panel order, for one `by` variable
strip_labels <- function(p) {
  unname(unlist(ggplot2::get_strip_labels(p)$facets))
}

test_that("lighthouse plots accept `by` variables with names that ggplot2 reserves", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  d <- contrasts_by_fixture()$data
  for (name in c("PANEL", "ROW", "COL", "SCALE_X", "SCALE_Y")) {
    d_name <- d
    d_name[[name]] <- d_name$cyl
    model <- lm(as.formula(paste("mpg ~", name, "* am")), data = d_name)
    contrasts <- modelbased::estimate_contrasts(
      model,
      contrast = "am",
      by = name
    )
    means <- modelbased::estimate_means(model, by = c(name, "am"))
    p <- plot(contrasts, means)
    expect_identical(nrow(ggplot2::ggplot_build(p)$layout$layout), 3L)
    expect_identical(strip_labels(p), c("4", "6", "8"))

    if (name == "PANEL") {
      p_data <- plot(contrasts, means, show_data = TRUE)
      built <- ggplot2::ggplot_build(p_data)
      expect_identical(nrow(built$data[[1]]), nrow(d))
      expect_identical(strip_labels(p_data), c("4", "6", "8"))
    }
  }

  # a `by` variable renamed to `.by_x` shows its levels, not the new name
  d_x <- d
  d_x$x <- d_x$cyl
  model <- lm(mpg ~ x * am, data = d_x)
  p <- plot(
    modelbased::estimate_contrasts(model, contrast = "am", by = "x"),
    modelbased::estimate_means(model, by = c("x", "am"))
  )
  expect_identical(strip_labels(p), c("4", "6", "8"))
})


test_that("`show_data = TRUE` leaves out numeric `by` levels that the contrasts lack", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  d <- contrasts_by_fixture()$data
  d$cyl <- as.numeric(as.character(d$cyl))
  model <- lm(mpg ~ cyl * am, data = d)
  contrasts <- suppressMessages(
    modelbased::estimate_contrasts(model, contrast = "am", by = "cyl=4")
  )
  means <- suppressMessages(
    modelbased::estimate_means(model, by = c("cyl=c(4,6,8)", "am"))
  )
  expect_no_warning({
    p <- plot(contrasts, means, show_data = TRUE)
  })
  built <- ggplot2::ggplot_build(p)
  expect_identical(nrow(built$layout$layout), 1L)
  expect_identical(nrow(built$data[[1]]), sum(d$cyl == 4))
})


test_that("a continuous axis keeps the x values of a contrast variable named like a plot column", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  for (name in c(
    "x",
    "y",
    "ymin",
    "ymax",
    "Mean1",
    "Mean2",
    "Level1",
    "Level2"
  )) {
    d <- mtcars
    d[[name]] <- d$wt
    model <- lm(as.formula(paste("mpg ~", name)), data = d)
    target <- paste0(name, "=c(2,2.5,4)")
    contrasts <- modelbased::estimate_contrasts(model, contrast = target)
    means <- modelbased::estimate_means(model, by = target)
    dp <- data_plot(contrasts, means)
    expect_identical(sort(unique(dp$geom_polygon$x)), c(2, 2.5, 4))
    expect_identical(sort(dp$geom_pointrange$x), c(2, 2.5, 4))
  }
})


test_that("continuous axis breaks print like the contrast levels", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  model <- lm(mpg ~ wt, data = mtcars)
  p <- plot(
    modelbased::estimate_contrasts(model, contrast = "wt=c(2,2.5,4)"),
    modelbased::estimate_means(model, by = "wt=c(2,2.5,4)")
  )
  expect_identical(
    ggplot2::ggplot_build(p)$layout$panel_params[[1]]$x$get_labels(),
    c("2", "2.5", "4")
  )
  fx <- contrasts_by_fixture()
  info <- attr(data_plot(fx$contrasts, fx$means), "info")
  expect_false("x_display" %in% names(info))
})


test_that("`show_data = TRUE` with a factor and a numeric `by` names the numeric values the means lack", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  set.seed(3)
  d <- data.frame(
    a = factor(rep(c("p", "q"), 60)),
    g = factor(rep(c("A", "B", "C"), each = 2, length.out = 120)),
    w = rep(c(2, 3, 5), each = 6, length.out = 120)
  )
  d$y <- rnorm(120)
  model <- lm(y ~ a * g + w, data = d)
  contrasts <- modelbased::estimate_contrasts(
    model,
    contrast = "a",
    by = c("g=c('A','B')", "w=c(2,3)")
  )
  means <- modelbased::estimate_means(
    model,
    by = c("a", "g=c('A','B')", "w=c(2,3)")
  )
  message <- error_text(plot(contrasts, means, show_data = TRUE))
  expect_match(message, "w is numeric", fixed = TRUE)

  # without the values the means lack, the levels the contrasts lack are left out
  on_grid <- d[d$w != 5, ]
  model <- lm(y ~ a * g + w, data = on_grid)
  contrasts <- modelbased::estimate_contrasts(
    model,
    contrast = "a",
    by = c("g=c('A','B')", "w=c(2,3)")
  )
  means <- modelbased::estimate_means(
    model,
    by = c("a", "g=c('A','B')", "w=c(2,3)")
  )
  points <- ggplot2::ggplot_build(
    plot(contrasts, means, show_data = TRUE)
  )$data[[1]]
  expect_identical(nrow(points), sum(on_grid$g != "C"))
})


test_that("the beams of lighthouse plots have the corners of `data_plot()`", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  fx <- contrasts_by_fixture()
  polygons <- data_plot(fx$contrasts, fx$means)$geom_polygon
  p <- plot(fx$contrasts, fx$means)
  built <- ggplot2::ggplot_build(p)
  beams <- built$data[[layer_index(p, "GeomLightbeam")]]
  groups <- sort(unique(polygons$group))
  expect_identical(nrow(beams), length(groups))
  for (k in seq_len(nrow(beams))) {
    rows <- polygons[polygons$group == groups[beams$group[k]], ]
    limits <- built$layout$panel_params[[beams$PANEL[k]]]$x$get_limits()
    expect_equal(as.numeric(beams$x[k]), match(rows$x[1], limits))
    expect_equal(as.numeric(beams$xend[k]), match(rows$x[2], limits))
    expect_equal(
      c(beams$y[k], beams$ymin[k], beams$ymax[k]),
      rows$y,
      tolerance = 1e-8
    )
  }
})


test_that("lighthouse plots keep a `by` variable named xend", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  s <- contrasts_factorial_data()
  s <- data.frame(a = s$a, xend = s$b, out = s$y)
  model <- lm(out ~ a * xend, data = s)
  contrasts <- modelbased::estimate_contrasts(
    model,
    contrast = "a",
    by = "xend"
  )
  means <- modelbased::estimate_means(model, by = c("a", "xend"))
  p <- plot(contrasts, means)
  built <- ggplot2::ggplot_build(p)

  expect_shape(built$layout$layout, nrow = 2L)
  beams <- built$data[[layer_index(p, "GeomLightbeam")]]
  expect_setequal(as.character(beams$PANEL), c("1", "2"))
})


test_that("lighthouse plots leave out a beam with a missing tip, with no warning", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  ir <- contrasts_iris()
  contrasts <- ir$contrasts
  contrasts$CI_low[2] <- NA
  p <- plot(contrasts, ir$means)
  expect_no_warning(ggplot2::ggplotGrob(p))
  grob <- ggplot2::layer_grob(p, layer_index(p, "GeomLightbeam"))[[1]]
  expect_length(unique(grob$id), 2L)
})


test_that("lighthouse plots stop for lighthouse data without three rows per contrast", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")

  ir <- contrasts_iris()
  dp <- data_plot(ir$contrasts, ir$means)
  dp$geom_polygon <- dp$geom_polygon[-1, ]
  expect_error(plot(dp), regexp = "three rows per contrast", fixed = TRUE)
})
