#' Plot method for autocorrelation of residuals checks
#'
#' The `plot()` method for the `performance::check_autocorrelation()`
#' function. It draws the residual autocorrelogram: the autocorrelation of the
#' residuals at each lag, with bounds at `+-1.96 / sqrt(n)`.
#'
#' @param colors Character vector of length two, indicating the colors (in
#'   hex-format) for the autocorrelation bars and the bounds.
#' @inheritParams data_plot
#' @inheritParams plot.see_check_normality
#'
#' @return A ggplot2-object.
#'
#' @examples
#' m <- lm(mpg ~ wt + cyl + gear + disp, data = mtcars)
#' result <- performance::check_autocorrelation(m)
#' plot(result)
#' @export
plot.see_check_autocorrelation <- function(
  x,
  size_line = 0.8,
  size_title = 12,
  size_axis_title = base_size,
  base_size = 10,
  theme = NULL,
  colors = c("#3aaf85", "#1b6ca8"),
  ...
) {
  dat <- attr(x, "acf", exact = TRUE)
  if (is.null(dat)) {
    insight::format_error(
      "The object contains no autocorrelation data. Please update the *performance* package and run `check_autocorrelation()` again." # nolint
    )
  }

  # handle alias
  dots <- list(...)
  if (!is.null(dots[["linewidth"]])) {
    size_line <- dots[["linewidth"]]
  }

  theme <- .set_default_theme(
    x,
    theme,
    base_size,
    size_axis_title,
    size_title,
    default_theme = theme_modern(
      base_size = base_size,
      plot.title.space = 3,
      axis.title.space = 5
    )
  )

  ggplot2::ggplot(dat, ggplot2::aes(x = .data$Lag, y = .data$ACF)) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey40") +
    ggplot2::geom_hline(
      yintercept = c(dat$CI_low[1], dat$CI_high[1]),
      colour = colors[2],
      linetype = "dashed",
      linewidth = size_line
    ) +
    ggplot2::geom_segment(
      ggplot2::aes(xend = .data$Lag, yend = 0),
      colour = colors[1],
      linewidth = size_line * 1.5
    ) +
    ggplot2::scale_x_continuous(breaks = function(limits) unique(round(pretty(limits)))) +
    ggplot2::labs(
      title = "Autocorrelation of Residuals",
      subtitle = "Bars should stay within the dashed lines",
      x = "Lag",
      y = "Autocorrelation"
    ) +
    theme
}
