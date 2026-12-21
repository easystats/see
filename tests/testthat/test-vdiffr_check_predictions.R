skip_on_cran()
skip_if_not_installed("vdiffr")

# Snapshot tests for check_model() plots
# These tests verify that diagnostic plots render consistently across versions.
# Related to #236 (snapshot tests) and #420 (large dataset performance).

# Helper function for reproducible vdiffr tests
expect_doppelganger_with_seed <- function(title, fig, seed = 123) {
  set.seed(seed)
  vdiffr::expect_doppelganger(
    title = title,
    fig = fig,
    variant = snapshot_variant()
  )
}

test_that("plot.see_check_predictions() renders correctly", {
  skip_if_not_installed("performance")

  data(mtcars)
  model <- lm(mpg ~ disp, data = mtcars)

  expect_doppelganger_with_seed(
    title = "check_predictions_no_range",
    fig = plot(performance::check_predictions(model))
  )

  expect_doppelganger_with_seed(
    title = "check_predictions_with_range",
    fig = plot(performance::check_predictions(model, check_range = TRUE))
  )

  expect_doppelganger_with_seed(
    title = "check_predictions_size_line",
    fig = plot(performance::check_predictions(model), size_line = 2)
  )

  expect_doppelganger_with_seed(
    title = "check_predictions_linewidth",
    fig = plot(performance::check_predictions(model), linewidth = 2)
  )
})


test_that("check_predicions - type and x_limits arguments work", {
  skip_if_not_installed("MASS")
  skip_if_not_installed("performance")
  set.seed(3)
  mu <- rpois(500, lambda = 3)
  x <- pmax(ceiling(rnorm(500, mu, mu * 3)), 0)
  quine.nb1 <- MASS::glm.nb(x ~ mu)

  expect_doppelganger_with_seed(
    title = "check_predicions_type_1",
    fig = plot(performance::check_predictions(quine.nb1))
  )

  expect_doppelganger_with_seed(
    title = "check_predicions_type_2",
    fig = plot(performance::check_predictions(
      quine.nb1,
      type = "discrete_dots"
    ))
  )

  expect_doppelganger_with_seed(
    title = "check_predicions_xlim_1",
    fig = plot(performance::check_predictions(
      quine.nb1,
      x_limits = c(0, 20)
    ))
  )

  expect_doppelganger_with_seed(
    title = "check_predicions_xlim_2, type-1",
    fig = plot(performance::check_predictions(
      quine.nb1,
      x_limits = c(0, 20),
      type = "discrete_dots"
    ))
  )

  expect_doppelganger_with_seed(
    title = "check_predicions_xlim_2, type-2",
    fig = plot(performance::check_predictions(
      quine.nb1,
      x_limits = c(0, 20),
      type = "discrete_both"
    ))
  )

  expect_doppelganger_with_seed(
    title = "check_predicions_xlim_2, type-3",
    fig = plot(performance::check_predictions(
      quine.nb1,
      x_limits = c(0, 20),
      type = "discrete_interval"
    ))
  )

  expect_doppelganger_with_seed(
    title = "check_predicions_xlim_2, type-4",
    fig = plot(
      performance::check_predictions(
        quine.nb1,
        x_limits = c(0, 20)
      ),
      type = "discrete_dots"
    )
  )

  expect_doppelganger_with_seed(
    title = "check_predicions_xlim_2, type-5",
    fig = plot(
      performance::check_predictions(
        quine.nb1,
        x_limits = c(0, 20)
      ),
      type = "discrete_both"
    )
  )

  expect_doppelganger_with_seed(
    title = "check_predicions_xlim_2, type-6",
    fig = plot(
      performance::check_predictions(
        quine.nb1,
        x_limits = c(0, 20)
      ),
      type = "discrete_interval"
    )
  )
})

test_that("check_predictions, brms-wiener", {
  skip_if_not_installed("bayestestR", minimum_version = "0.20.0")
  skip_if_not_installed("performance", minimum_version = "0.18.3")

  skip_on_cran()
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_installed("rstan")
  skip_if_not_installed("rtdists")
  skip_if_not_installed("RWiener")

  m <- insight::download_model("brms_wiener_1")
  skip_if(is.null(m))

  old_opt <- getOption("wiener_backend")
  options(wiener_backend = "rtdists")
  on.exit(options(wiener_backend = old_opt))

  expect_doppelganger_with_seed(
    title = "check_predicions_wiener_1",
    fig = plot(performance::check_predictions(m))
  )
})
