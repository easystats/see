skip_if_not_installed("vdiffr")

test_that("`plot.see_parameters_model()` works", {
  m <- lm(mpg ~ wt + cyl + gear + disp, data = mtcars)
  result <- parameters::model_parameters(m)
  expect_s3_class(plot(result), "gg")

  vdiffr::expect_doppelganger(
    title = "plot.model_parameters_1",
    fig = plot(result),
    variant = snapshot_variant()
  )
  vdiffr::expect_doppelganger(
    title = "plot.model_parameters_no_dir",
    fig = plot(result, show_direction = FALSE),
    variant = snapshot_variant()
  )
})


test_that("`plot.see_parameters_model()` sort parameter works for fixed effects", {
  m <- lm(mpg ~ wt + cyl + gear + disp, data = mtcars)
  result <- parameters::model_parameters(m)
  # Test sort = TRUE (should be same as ascending)
  p1 <- plot(result, sort = TRUE)
  expect_s3_class(p1, "gg")

  # Test sort = "ascending"
  p2 <- plot(result, sort = "ascending")
  expect_s3_class(p2, "gg")

  # Test sort = "descending"
  p3 <- plot(result, sort = "descending")
  expect_s3_class(p3, "gg")
  # Test with labels
  p4 <- plot(result, sort = "ascending", show_labels = TRUE)
  expect_s3_class(p4, "gg")
  vdiffr::expect_doppelganger(
    title = "plot.model_parameters_sort_ascending",
    fig = plot(result, sort = "ascending", show_labels = TRUE),
    variant = snapshot_variant()
  )
  vdiffr::expect_doppelganger(
    title = "plot.model_parameters_sort_descending",
    fig = plot(result, sort = "descending", show_labels = TRUE),
    variant = snapshot_variant()
  )
})


test_that("`plot.see_parameters_model()` errors for anova tables", {
  skip_if_not_installed("parameters")
  data(iris)
  m <- aov(Sepal.Length ~ Species, data = iris)
  mp <- parameters::model_parameters(m)
  expect_error(plot(mp), regex = "Plots cannot be created")
})


test_that("`plot.see_parameters_model()` random parameters works", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("parameters")

  data(sleepstudy, package = "lme4")
  s_mod <- lme4::lmer(Reaction ~ Days + (Days | Subject), data = sleepstudy)

  out <- parameters::model_parameters(s_mod)
  vdiffr::expect_doppelganger(
    title = "plot.model_parameters_random_0",
    fig = plot(out),
    variant = snapshot_variant()
  )

  out <- parameters::model_parameters(s_mod, group_level = TRUE)
  vdiffr::expect_doppelganger(
    title = "plot.model_parameters_random_1",
    fig = plot(out),
    variant = snapshot_variant()
  )

  out <- parameters::model_parameters(s_mod, group_level = TRUE)
  vdiffr::expect_doppelganger(
    title = "plot.model_parameters_random_2",
    fig = plot(out, show_labels = TRUE),
    variant = snapshot_variant()
  )

  out <- parameters::model_parameters(s_mod, group_level = TRUE)
  vdiffr::expect_doppelganger(
    title = "plot.model_parameters_random_3",
    fig = plot(out, show_labels = TRUE, size_text = 5),
    variant = snapshot_variant()
  )

  out <- parameters::model_parameters(s_mod, group_level = TRUE)
  vdiffr::expect_doppelganger(
    title = "plot.model_parameters_random_4",
    fig = plot(out, sort = "ascending", show_labels = TRUE),
    variant = snapshot_variant()
  )

  out <- parameters::model_parameters(s_mod, group_level = TRUE)
  vdiffr::expect_doppelganger(
    title = "plot.model_parameters_random_5",
    fig = plot(out, sort = "ascending", show_labels = TRUE, n_columns = 2),
    variant = snapshot_variant()
  )

  out <- parameters::model_parameters(s_mod, group_level = TRUE)
  vdiffr::expect_doppelganger(
    title = "plot.model_parameters_random_6",
    fig = plot(
      out,
      sort = "ascending",
      show_labels = TRUE,
      show_intercept = FALSE
    ),
    variant = snapshot_variant()
  )
})


test_that("`plot.see_parameters_model()` random parameters works", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("parameters")
  data(sleepstudy, package = "lme4")

  set.seed(12345)
  sleepstudy$grp <- sample.int(5, size = 180, replace = TRUE)
  model <- lme4::lmer(
    Reaction ~ Days + (1 | grp) + (1 | Subject),
    data = sleepstudy
  )
  out <- parameters::model_parameters(model, group_level = TRUE)
  vdiffr::expect_doppelganger(
    title = "plot.model_parameters_doublerandom",
    fig = plot(out),
    variant = snapshot_variant()
  )
})


test_that("`plot.see_parameters_model()` random parameters works", {
  skip_if_not_installed("mgcv")
  skip_if_not_installed("parameters")

  data(mtcars)
  m <- mgcv::gam(mpg ~ s(wt) + cyl + gear + disp, data = mtcars)
  result <- parameters::model_parameters(m)
  vdiffr::expect_doppelganger(
    title = "plot.model_parameters_gam",
    fig = plot(result),
    variant = snapshot_variant()
  )
})

test_that("`plot.see_parameters_model()` uses pretty parameter names", {
  m <- lm(mpg ~ factor(cyl) + wt, data = mtcars)
  p <- plot(parameters::model_parameters(m))
  y_labels <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]$y$get_labels()
  expect_setequal(y_labels, c("wt", "cyl [6]", "cyl [8]"))
})

test_that("`plot.see_parameters_model()` labels negative values with a minus sign", {
  skip_if_not_installed("parameters")
  m <- lm(mpg ~ wt + hp, data = mtcars)
  p <- plot(parameters::model_parameters(m))
  labels <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]$x$get_labels()
  expect_true(any(startsWith(labels, "\u2212")))
  expect_false(any(startsWith(labels, "-")))
})
