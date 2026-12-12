skip_if_not_installed("performance")
skip_if_not_installed("carData")

# `label_obs` labels the same observations in all check_model() panels that
# show observations (easystats/performance#849). Checks use the layers of the
# ggplot objects.

.text_layers <- function(p) {
  geoms <- vapply(p$layers, function(l) class(l$geom)[1], character(1))
  which(geoms %in% c("GeomText", "GeomTextRepel"))
}

# labels and coordinates of the first text layer of a panel, or NULL
.labels_of <- function(p) {
  layers <- .text_layers(p)
  if (!length(layers)) {
    return(NULL)
  }
  ggplot2::layer_data(p, layers[1])[c("x", "y", "label")]
}

.point_data <- function(p) {
  geoms <- vapply(p$layers, function(l) class(l$geom)[1], character(1))
  ggplot2::layer_data(p, which(geoms == "GeomPoint")[1])
}

# the Davis example of performance#849: case 12 is highly influential
data(Davis, package = "carData")
Davis <- stats::na.omit(Davis)
davis_model <- lm(repwt ~ weight * sex, data = Davis)
davis_check <- performance::check_model(
  davis_model,
  check = c("linearity", "qq", "homogeneity", "outliers"),
  panel = FALSE
)
point_panels <- c("NCV", "HOMOGENEITY", "OUTLIERS", "QQ")


test_that("label_obs = FALSE keeps the default output", {
  p <- plot(davis_check)
  expect_null(.labels_of(p$NCV))
  expect_null(.labels_of(p$HOMOGENEITY))
  expect_null(.labels_of(p$QQ))
  expect_identical(
    .labels_of(p$OUTLIERS)$label[1:5],
    c(12L, 109L, 60L, 21L, 48L)
  )
  expect_identical(
    lapply(plot(davis_check, label_obs = FALSE), function(i) length(i$layers)),
    lapply(p, function(i) length(i$layers))
  )
})


test_that("label_obs = TRUE labels the influential case 12 in all point panels", {
  p <- plot(davis_check, label_obs = TRUE)
  for (panel in point_panels) {
    labels <- .labels_of(p[[panel]])
    expect_identical(as.integer(labels$label[1]), 12L, info = panel)
  }
  expect_identical(nrow(.labels_of(p$NCV)), 1L)

  # labels sit on the plotted points
  for (panel in c("NCV", "HOMOGENEITY")) {
    labels <- .labels_of(p[[panel]])
    points <- .point_data(p[[panel]])
    expect_identical(
      nrow(merge(labels[c("x", "y")], points[c("x", "y")])),
      1L,
      info = panel
    )
  }
  expect_equal(
    .labels_of(p$NCV)$y,
    stats::residuals(davis_model)[["12"]],
    ignore_attr = TRUE
  )

  # case 12 has the smallest residual, so it is the first QQ point
  qq_points <- .point_data(p$QQ)
  qq_label <- .labels_of(p$QQ)
  expect_identical(qq_label$x, qq_points$x[1])
  expect_identical(qq_label$y, qq_points$y[1])
})


test_that("label_obs = n labels the n largest Cook's distances", {
  p <- plot(davis_check, label_obs = 3)
  top <- order(stats::cooks.distance(davis_model), decreasing = TRUE)[1:3]
  for (panel in point_panels) {
    labels <- .labels_of(p[[panel]])
    expect_setequal(as.integer(labels$label), top)
  }
  expect_error(
    plot(davis_check, label_obs = 0),
    regex = "label_obs"
  )
  expect_error(
    plot(davis_check, label_obs = "a"),
    regex = "label_obs"
  )
})


test_that("label_obs labels the QQ points of a gaussian glm", {
  model <- glm(mpg ~ wt + hp, data = mtcars)
  x <- performance::check_model(model, panel = FALSE)
  p <- plot(x, label_obs = 2)
  top <- order(stats::cooks.distance(model), decreasing = TRUE)[1:2]
  expect_setequal(as.integer(.labels_of(p$OUTLIERS)$label), top)
  qq_label <- .labels_of(p$QQ)
  expect_setequal(as.integer(qq_label$label), top)
  # each label sits on the point with the rank of its absolute standardized
  # deviance residual
  points <- .point_data(p$QQ)
  point_row <- vapply(
    seq_len(nrow(qq_label)),
    function(i) {
      which(
        abs(points$x - qq_label$x[i]) < 1e-8 &
          abs(points$y - qq_label$y[i]) < 1e-8
      )
    },
    integer(1)
  )
  expect_identical(
    point_row,
    as.integer(rank(abs(stats::rstandard(model)))[as.integer(qq_label$label)])
  )
})


test_that("label_obs skips the QQ panel of simulated residuals", {
  model <- glm(am ~ wt + hp, data = mtcars, family = binomial())
  x <- performance::check_model(model, panel = FALSE)
  skip_if_not(inherits(x$QQ, "performance_simres"))
  p <- plot(x, label_obs = 2)
  expect_null(.labels_of(p$QQ))
  expect_identical(nrow(.labels_of(p$OUTLIERS)), 2L)
})


test_that("label_obs keeps labeled observations when dots are sampled", {
  x <- davis_check
  attr(x, "maximum_dots") <- 40
  p <- plot(x, label_obs = TRUE)
  for (panel in c("NCV", "HOMOGENEITY")) {
    expect_lt(nrow(.point_data(p[[panel]])), nrow(Davis))
    expect_identical(as.integer(.labels_of(p[[panel]])$label), 12L)
  }
  expect_identical(as.integer(.labels_of(p$QQ)$label), 12L)
})


test_that("label_obs needs the influential observations data", {
  x <- performance::check_model(
    davis_model,
    check = c("linearity", "qq"),
    panel = FALSE
  )
  expect_message(plot(x, label_obs = TRUE), regex = "outliers")
  p <- suppressMessages(plot(x, label_obs = TRUE))
  expect_null(.labels_of(p$NCV))
})


test_that("label_obs uses the Index column of the QQ data, if present", {
  # QQ data with an `Index` column, as in performance with
  # easystats/performance#1112. A mixed model has no rank mapping
  skip_if_not_installed("lme4")
  model <- lme4::lmer(
    Reaction ~ Days + (Days | Subject),
    data = lme4::sleepstudy
  )
  x <- suppressMessages(performance::check_model(model, panel = FALSE))
  skip_if(is.null(x$INFLUENTIAL) || !is.data.frame(x$QQ))
  residuals_model <- stats::residuals(model)
  x$QQ$Index <- NULL
  p_without <- plot(x, label_obs = 3)
  expect_null(.labels_of(p_without$QQ))

  x$QQ$Index <- order(residuals_model)
  p <- plot(x, label_obs = 3)
  top <- order(x$INFLUENTIAL$Cooks_Distance, decreasing = TRUE)[1:3]
  qq_label <- .labels_of(p$QQ)
  expect_setequal(as.integer(qq_label$label), x$INFLUENTIAL$Index[top])
  # each label sits on the point with the rank of the residual of its
  # observation
  points <- .point_data(p$QQ)
  point_row <- vapply(
    seq_len(nrow(qq_label)),
    function(i) {
      which(
        abs(points$x - qq_label$x[i]) < 1e-8 &
          abs(points$y - qq_label$y[i]) < 1e-8
      )
    },
    integer(1)
  )
  expect_identical(
    point_row,
    match(as.integer(qq_label$label), x$QQ$Index)
  )
})
