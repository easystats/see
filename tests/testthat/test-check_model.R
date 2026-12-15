test_that("`check_model()` works with lm", {
  skip_on_cran()
  skip_if_not_installed("merDeriv")

  data(mtcars)
  m <- lm(mpg ~ wt + cyl + gear + disp, data = mtcars)
  set.seed(123)
  x <- performance::check_model(m)
  # vdiffr test is too fragile for this complex of an output
  expect_s3_class(x, "check_model")
  # still works with character values for theme
  x <- performance::check_model(m, theme = "ggplot2::theme_dark")
})


test_that("plot() of check_model() says when the panels don't fit the device", {
  skip_on_cran()
  skip_if_not_installed("performance")

  m <- lm(mpg ~ wt + cyl + gear + disp, data = mtcars)
  set.seed(123)
  x <- performance::check_model(m)
  # stop the message lines from wrapping, so fixed matches work
  old_width <- options(width = 300)
  on.exit(options(old_width), add = TRUE)

  size_message <- function(expr) {
    grep(
      "panels are too small",
      capture_messages(expr),
      value = TRUE,
      fixed = TRUE
    )
  }

  # 7 x 5 in, the default figure size of HTML output in Quarto and R Markdown
  grDevices::pdf(NULL, width = 7, height = 5)
  msg <- size_message(print(plot(x)))
  expect_length(msg, 1)
  expect_match(
    msg,
    "for this 7 x 5 inches device: each row gets 0.45 inches",
    fixed = TRUE
  )
  expect_match(
    msg,
    "Make the plot window or device at least 7 inches tall",
    fixed = TRUE
  )
  expect_match(msg, "plot(check_model(model, panel = FALSE))", fixed = TRUE)
  # printing check_model() hides other plot messages, but not this one
  expect_length(size_message(print(x)), 1)

  # in a knitr document, the message names the chunk options
  old <- options(knitr.in.progress = TRUE)
  on.exit(options(old), add = TRUE)
  expect_match(
    size_message(print(plot(x))),
    "Set the chunk option `fig.height` to at least 7 (`fig-height` in Quarto)",
    fixed = TRUE
  )
  options(old)

  # no message and no error if the drawn grid can't be read
  grid::grid.display.list(FALSE)
  on.exit(grid::grid.display.list(TRUE), add = TRUE)
  expect_no_message(print(plot(x)), message = "panels are too small")
  grid::grid.display.list(TRUE)
  grDevices::dev.off()

  # too narrow for two columns
  grDevices::pdf(NULL, width = 3, height = 12)
  expect_message(print(plot(x)), "at least 4 inches wide", fixed = TRUE)
  grDevices::dev.off()

  # large enough
  grDevices::pdf(NULL, width = 7, height = 10)
  expect_no_message(print(plot(x)), message = "panels are too small")
  grDevices::dev.off()
})


test_that("plot() of check_model() skips the size message on ark's hidden device", {
  skip_on_cran()
  skip_if_not_installed("performance")

  m <- lm(mpg ~ wt + cyl + gear + disp, data = mtcars)
  set.seed(123)
  x <- performance::check_model(m)

  grDevices::pdf(NULL, width = 7, height = 5)
  on.exit(grDevices::dev.off(), add = TRUE)

  # Positron's hidden 480 x 480 px device: no message
  local_mocked_bindings(
    .device_name = function() ".ark.graphics.device",
    .device_pixels = function() c(480, 480)
  )
  expect_no_message(print(plot(x)), message = "panels are too small")

  # ark that reports the Plots pane size: the check still runs
  local_mocked_bindings(.device_pixels = function() c(504, 360))
  expect_message(print(plot(x)), "panels are too small", fixed = TRUE)
})


test_that("`check_model()` plots use base_size and the title sizes", {
  skip_on_cran()
  m <- lm(mpg ~ wt + cyl + gear + disp, data = mtcars)
  x <- performance::check_model(
    m,
    base_size = 16,
    size_title = 20,
    size_axis_title = 6,
    panel = FALSE
  )
  p <- plot(x)
  expect_identical(
    vapply(p, \(i) i$theme$text$size, numeric(1)),
    rep(16, length(p)),
    ignore_attr = TRUE
  )
  expect_identical(p[[1]]$theme$plot.title$size, 20)
  expect_identical(p[[1]]$theme$axis.title$size, 6)

  # a theme from the user still wins
  x <- performance::check_model(
    m,
    theme = ggplot2::theme_dark(base_size = 20),
    panel = FALSE
  )
  expect_identical(plot(x)[[1]]$theme$text$size, 20)
})


test_that("plot() of check_model() returns an object that can be extended", {
  skip_on_cran()
  skip_if_not_installed("performance")

  m <- lm(mpg ~ wt + cyl + gear + disp, data = mtcars)
  set.seed(123)
  x <- performance::check_model(m)

  grDevices::pdf(NULL, width = 7, height = 10)
  on.exit(grDevices::dev.off(), add = TRUE)

  # plot() draws nothing
  p <- expect_no_message(plot(x), message = "panels are too small")
  expect_s3_class(p, c("see_check_model_panel", "patchwork", "ggplot"))
  expect_length(grid::grid.ls(print = FALSE)$name, 0)

  # `&` and `+` keep the class, and printing draws the panels once
  p2 <- p & ggplot2::theme_bw()
  expect_s3_class(p2, "see_check_model_panel")
  expect_s3_class(p + ggplot2::theme_bw(), "see_check_model_panel")
  expect_identical(
    p2$patches$plots[[1]]$theme$panel.background,
    ggplot2::theme_bw()$panel.background
  )
  expect_identical(print(p2), p2)
  expect_length(grid::grid.ls(recursive = FALSE, print = FALSE)$name, 1)
})
