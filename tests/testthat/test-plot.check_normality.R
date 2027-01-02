skip_if_not_installed("vdiffr")

test_that("`plot.see_check_normality()` works", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("qqplotr")

  set.seed(123)
  # plot() looks up the model by name, also in the global environment
  assign("m_lm", lm_mtcars(), envir = globalenv())
  result1 <- performance::check_normality(m_lm)
  result2 <- performance::check_normality(m_lm)
  result3 <- performance::check_normality(m_lm)

  set.seed(123)
  data(sleepstudy, package = "lme4")
  m_lmer <<- lme4::lmer(Reaction ~ Days + (Days | Subject), sleepstudy)
  result4 <- performance::check_normality(m_lmer, "random")
  result5 <- performance::check_normality(m_lmer, "fixed")

  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "check_normality works - lm - density",
    fig = plot(result1),
    variant = snapshot_variant()
  )

  vdiffr::expect_doppelganger(
    title = "check_normality works - lm - qq",
    fig = plot(result2, type = "qq"),
    variant = snapshot_variant()
  )

  vdiffr::expect_doppelganger(
    title = "check_normality works - lm - pp",
    fig = plot(result3, type = "pp"),
    variant = snapshot_variant()
  )

  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "check_normality works - lmer - random",
    fig = plot(result4),
    variant = snapshot_variant()
  )

  vdiffr::expect_doppelganger(
    title = "check_normality works - lmer - fixed",
    fig = plot(result5),
    variant = snapshot_variant()
  )
})


test_that("`plot.see_check_normality()` works with FA", {
  skip_if_not_installed("psych")
  skip_if_not_installed("discovr")
  skip_if_not_installed("parameters")
  skip_if_not_installed("performance")
  skip_if_not_installed("qqplotr")

  raq_items <- as.data.frame(discovr::raq)
  raq_items$id <- NULL

  raq_fa <- parameters::factor_analysis(
    raq_items,
    n = 4,
    scores = "tenBerge",
    cor = "poly",
    standardize = FALSE
  )

  out <- performance::check_normality(raq_fa)
  vdiffr::expect_doppelganger(
    title = "check_normality works - FA - nodetrend",
    fig = plot(out, detrend = FALSE),
    variant = snapshot_variant()
  )
  vdiffr::expect_doppelganger(
    title = "check_normality works - FA - detrend",
    fig = plot(out, detrend = TRUE),
    variant = snapshot_variant()
  )
  vdiffr::expect_doppelganger(
    title = "check_normality works - FA - pp",
    fig = plot(out, type = "pp"),
    variant = snapshot_variant()
  )
})


test_that("`.plot_diag_qq()` draws the Q-Q type that the data's `qq_type` names", {
  set.seed(123)
  res <- stats::rnorm(50)
  half <- data.frame(
    x = stats::qnorm((stats::ppoints(50) + 1) / 2),
    y = sort(abs(res))
  )
  attr(half, "qq_type") <- "halfnormal"
  normal <- data.frame(x = stats::qnorm(stats::ppoints(50)), y = sort(res))
  attr(normal, "qq_type") <- "normal"

  # TRUE if the plot has a Q-Q line against half-normal quantiles
  is_halfnormal <- function(p) {
    qq_lines <- Filter(function(l) inherits(l$stat, "StatQqLine"), p$layers)
    length(qq_lines) == 1 &&
      !is.null(qq_lines[[1]]$stat_params$distribution) &&
      qq_lines[[1]]$stat_params$distribution(0.5) > 0.5
  }
  gamma_info <- list(is_binomial = FALSE, is_count = FALSE)
  count_info <- list(is_binomial = FALSE, is_count = TRUE)

  # half-normal data from a Gamma model, e.g. glm(family = Gamma)
  p <- .plot_diag_qq(half, size_point = 1, size_line = 0.5, model_info = gamma_info)
  expect_true(is_halfnormal(p))
  expect_identical(p$labels$y, "|Deviance Residuals|")
  dots <- ggplot2::layer_data(p, 1)
  expect_identical(dots$x, half$x)
  expect_identical(dots$y, half$y)

  # signed residuals from a count model, e.g. pscl::zeroinfl()
  p <- .plot_diag_qq(normal, size_point = 1, size_line = 0.5, model_info = count_info)
  expect_false(is_halfnormal(p))
  expect_identical(p$labels$y, "Sample Quantiles")

  # without `qq_type`, the model family decides
  attr(half, "qq_type") <- NULL
  attr(normal, "qq_type") <- NULL
  p <- .plot_diag_qq(half, size_point = 1, size_line = 0.5, model_info = count_info)
  expect_true(is_halfnormal(p))
  p <- .plot_diag_qq(normal, size_point = 1, size_line = 0.5, model_info = gamma_info)
  expect_false(is_halfnormal(p))
})
