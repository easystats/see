#' Heatmap fit plot for binary outcome models
#'
#' Plots the fit of predicted probabilities to a binary outcome, after
#' Esarey and Pierce (2012). The plot shows a LOESS smooth of the observed
#' outcome against the predicted probability, the 45-degree line of a perfect
#' fit, and a heat map of p-values. The p-value at a point is the share of
#' smooths of outcomes simulated from the predicted probabilities that lie at
#' least as far from the 45-degree line as that point. Dark cells mark
#' deviations that the model rarely produces if it fits.
#'
#' @param x A model of class `glm` with a binomial family, or a numeric vector
#'   of predicted probabilities between 0 and 1.
#' @param y A vector of observed outcomes with values 0 and 1, or a logical
#'   vector. Ignored if `x` is a model.
#' @param reps Number of simulated outcome vectors used for the p-values.
#' @param span The `span` of the LOESS smooth. See [stats::loess()].
#' @param n_grid Number of grid points on each axis of the heat map.
#' @param ... Currently ignored.
#'
#' @return A ggplot2-object.
#'
#' @references Esarey, J., and Pierce, A. (2012). Assessing fit quality and
#'   testing for misspecification in binary-dependent variable models.
#'   Political Analysis, 20(4), 480-500.
#'
#' @examples
#' model <- glm(vs ~ mpg + cyl, data = mtcars, family = binomial())
#' set.seed(123)
#' heatmap_fit(model, reps = 200)
#' @export
heatmap_fit <- function(
  x,
  y = NULL,
  reps = 1000,
  span = 0.75,
  n_grid = 50,
  ...
) {
  if (inherits(x, "glm")) {
    if (!identical(stats::family(x)$family, "binomial")) {
      insight::format_error("`x` must be a `glm` with a binomial family.")
    }
    y <- insight::get_response(x)
    predicted <- stats::fitted(x)
  } else {
    predicted <- x
  }
  if (is.factor(y)) {
    y <- as.integer(y) - 1L
  }
  y <- as.numeric(y)
  if (
    !is.numeric(predicted) ||
      length(predicted) != length(y) ||
      anyNA(c(predicted, y)) ||
      any(predicted < 0 | predicted > 1) ||
      !all(y %in% c(0, 1))
  ) {
    insight::format_error(
      "Please provide predicted probabilities between 0 and 1 and observed outcomes of 0 and 1, of the same length and without missing values."
    )
  }

  x_grid <- seq(
    min(predicted),
    max(predicted),
    length.out = n_grid
  )
  smooth_at <- function(outcome) {
    fit <- stats::loess(
      outcome ~ predicted,
      data = data.frame(outcome = outcome, predicted = predicted),
      span = span,
      control = stats::loess.control(surface = "direct")
    )
    pmin(pmax(stats::predict(fit, data.frame(predicted = x_grid)), 0), 1)
  }

  observed <- smooth_at(y)
  simulated <- vapply(
    seq_len(reps),
    function(i) smooth_at(stats::rbinom(length(predicted), 1, predicted)),
    numeric(n_grid)
  )
  # distance of the simulated smooths from the 45-degree line, per grid point
  distance <- abs(simulated - x_grid)

  # p-value of every cell: share of simulated smooths at least as far from
  # the 45-degree line as the cell
  y_grid <- seq(0, 1, length.out = n_grid)
  heat <- expand.grid(x = x_grid, y = y_grid)
  heat$p <- unlist(lapply(seq_len(n_grid), function(i) {
    colMeans(outer(distance[i, ], abs(y_grid - x_grid[i]), ">="))
  }))
  fit_line <- data.frame(x = x_grid, y = observed)

  ggplot2::ggplot() +
    ggplot2::geom_raster(
      data = heat,
      ggplot2::aes(x = .data$x, y = .data$y, fill = .data$p)
    ) +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
    ggplot2::geom_line(
      data = fit_line,
      ggplot2::aes(x = .data$x, y = .data$y),
      linewidth = 1
    ) +
    ggplot2::scale_fill_gradient(
      low = "grey20",
      high = "white",
      limits = c(0, 1)
    ) +
    ggplot2::scale_x_continuous(expand = c(0, 0)) +
    ggplot2::scale_y_continuous(expand = c(0, 0)) +
    ggplot2::coord_cartesian(ylim = c(0, 1)) +
    ggplot2::labs(
      x = "Predicted probability",
      y = "Observed proportion",
      fill = "p-value"
    )
}
