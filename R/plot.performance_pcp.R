#' Plot method for the percentage of correct predictions
#'
#' The `plot()` method for `performance::performance_pcp()`. It draws the
#' proportion of correctly predicted outcomes of a model with binary outcome as
#' a bar with its confidence interval. With the default
#' `method = "Herron"` of `performance_pcp()`, this proportion is the expected
#' proportion correctly predicted (ePCP) of Herron (1999), as used by Esarey
#' and Pierce (2012). Pass the results of several models to draw their bars
#' side by side.
#'
#' @param x A result of `performance::performance_pcp()`.
#' @param ... Further results of `performance::performance_pcp()`, to plot next
#'   to `x`. Other arguments are ignored. Use named arguments to label the
#'   models in the plot.
#' @param labels Labels of the models, in the order `x`, then the results in
#'   `...`. By default, the plot uses the names of the arguments in `...` and
#'   `"Model 1"`, `"Model 2"`, and so on for the others.
#' @param show_null Logical. If `TRUE`, the plot adds the percentage of
#'   correct predictions of the null model of each model as a point.
#'
#' @return A ggplot2-object.
#'
#' @references
#' - Herron, M. (1999). Postestimation Uncertainty in Limited Dependent
#'   Variable Models. Political Analysis, 8, 83-98.
#' - Esarey, J., and Pierce, A. (2012). Assessing fit quality and testing for
#'   misspecification in binary-dependent variable models. Political Analysis,
#'   20(4), 480-500.
#'
#' @examplesIf insight::check_if_installed("performance", quietly = TRUE)
#' m1 <- glm(vs ~ mpg, data = mtcars, family = binomial())
#' m2 <- glm(vs ~ mpg + cyl, data = mtcars, family = binomial())
#' pcp1 <- performance::performance_pcp(m1)
#' pcp2 <- performance::performance_pcp(m2)
#' plot(pcp1)
#' plot(pcp1, pcp2, labels = c("mpg", "mpg + cyl"), show_null = TRUE)
#' @export
plot.performance_pcp <- function(x, ..., labels = NULL, show_null = FALSE) {
  if (!is.logical(show_null) || length(show_null) != 1L || is.na(show_null)) {
    insight::format_error("`show_null` must be `TRUE` or `FALSE`.")
  }
  models <- c(list(x), list(...))
  is_pcp <- vapply(models, inherits, logical(1), what = "performance_pcp")
  extra_names <- c("", names(models)[-1])
  models <- models[is_pcp]
  extra_names <- extra_names[is_pcp]
  if (is.null(labels)) {
    labels <- ifelse(
      nzchar(extra_names),
      extra_names,
      paste("Model", seq_along(models))
    )
    if (length(models) == 1L) {
      labels <- "Model"
    }
  }
  if (length(labels) != length(models)) {
    insight::format_error(
      "`labels` must have one element per `performance_pcp` result."
    )
  }

  dat <- do.call(rbind, lapply(seq_along(models), function(i) {
    data_plot(models[[i]], label = labels[i])
  }))
  dat$Model <- factor(dat$Model, levels = unique(dat$Model))

  p <- ggplot2::ggplot(
    dat,
    ggplot2::aes(x = .data$Model, y = .data$Estimate)
  ) +
    ggplot2::geom_col(fill = "grey70", width = 0.6) +
    ggplot2::geom_errorbar(
      ggplot2::aes(ymin = .data$CI_low, ymax = .data$CI_high),
      width = 0.2
    )
  if (show_null) {
    p <- p +
      ggplot2::geom_point(
        ggplot2::aes(y = .data$Null),
        shape = 18,
        size = 3,
        colour = "firebrick"
      )
  }
  p +
    ggplot2::coord_cartesian(ylim = c(0, 1)) +
    ggplot2::labs(x = NULL, y = "Proportion of correct predictions")
}


#' @export
data_plot.performance_pcp <- function(x, data = NULL, label = "Model", ...) {
  data.frame(
    Model = label,
    Estimate = x$pcp_model,
    CI_low = x$model_ci_low,
    CI_high = x$model_ci_high,
    Null = x$pcp_m0,
    stringsAsFactors = FALSE
  )
}
