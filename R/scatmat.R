#' Scatterplot matrix
#'
#' Create a scatterplot matrix of the numeric columns of a data frame, similar
#' to `GGally::ggscatmat()`. The diagonal shows the density of each variable,
#' the lower triangle shows scatterplots, and the upper triangle shows the
#' correlation coefficients. The panels are composed with *patchwork*.
#'
#' @param data A data frame.
#' @param columns A character vector of column names, or a numeric vector of
#'   column positions, of the variables to plot. By default, all numeric
#'   columns that are not used as `group`.
#' @param group Optional name of a column in `data` that maps to the colour
#'   of points, densities, and correlation coefficients. It is converted to a
#'   factor.
#' @param method Correlation coefficient shown in the upper triangle. One of
#'   `"pearson"` (default), `"spearman"`, or `"kendall"`. With `group`, the
#'   coefficient is computed for each group.
#' @param alpha Transparency of points and densities.
#' @param size Size of points.
#' @param digits Number of digits of the correlation coefficients.
#'
#' @return A *patchwork* object.
#'
#' @examplesIf require("patchwork", quietly = TRUE)
#' library(see)
#'
#' scatmat(iris)
#' scatmat(iris, columns = 1:3, group = "Species")
#' @export
scatmat <- function(
  data,
  columns = NULL,
  group = NULL,
  method = c("pearson", "spearman", "kendall"),
  alpha = 0.6,
  size = 1.5,
  digits = 2
) {
  method <- match.arg(method)
  data <- as.data.frame(data)

  if (!is.null(group)) {
    if (!is.character(group) || length(group) != 1L || !group %in% names(data)) {
      insight::format_error("`group` must be the name of one column in `data`.")
    }
    data[[group]] <- as.factor(data[[group]])
  }
  if (is.null(columns)) {
    columns <- names(data)[vapply(data, is.numeric, logical(1))]
    columns <- setdiff(columns, group)
  } else if (is.numeric(columns)) {
    columns <- names(data)[columns]
  }
  if (length(columns) < 2L || !all(columns %in% names(data))) {
    insight::format_error("`columns` must select at least two columns of `data`.")
  }
  if (!all(vapply(data[columns], is.numeric, logical(1)))) {
    insight::format_error("All selected `columns` must be numeric.")
  }

  n <- length(columns)
  colour <- if (is.null(group)) NULL else group
  panels <- vector("list", n * n)

  for (i in seq_len(n)) {
    for (j in seq_len(n)) {
      xv <- columns[j]
      yv <- columns[i]
      aes_col <- if (is.null(colour)) {
        ggplot2::aes()
      } else {
        ggplot2::aes(colour = .data[[colour]], fill = .data[[colour]])
      }
      if (i == j) {
        p <- ggplot2::ggplot(data, ggplot2::aes(x = .data[[xv]])) +
          ggplot2::geom_density(aes_col, alpha = alpha, linewidth = 0.4)
      } else if (i > j) {
        p <- ggplot2::ggplot(data, ggplot2::aes(x = .data[[xv]], y = .data[[yv]])) +
          ggplot2::geom_point(aes_col, alpha = alpha, size = size)
      } else {
        p <- .scatmat_cor(data, xv, yv, colour, method, digits)
      }
      p <- p + theme_modern() + ggplot2::theme(
        axis.title.x = ggplot2::element_blank(),
        axis.title.y = ggplot2::element_blank(),
        legend.position = "none"
      )
      if (i < n) {
        p <- p + ggplot2::theme(axis.text.x = ggplot2::element_blank())
      }
      if (j > 1L) {
        p <- p + ggplot2::theme(axis.text.y = ggplot2::element_blank())
      }
      if (j == 1L) {
        p <- p + ggplot2::labs(y = yv) +
          ggplot2::theme(axis.title.y = ggplot2::element_text())
      }
      if (i == n) {
        p <- p + ggplot2::labs(x = xv) +
          ggplot2::theme(axis.title.x = ggplot2::element_text())
      }
      if (!is.null(colour)) {
        p <- p + scale_color_see() + scale_fill_see()
      }
      panels[[(i - 1L) * n + j]] <- p
    }
  }

  patchwork::wrap_plots(panels, ncol = n)
}


.scatmat_cor <- function(data, xv, yv, colour, method, digits) {
  groups <- if (is.null(colour)) list(all = data) else split(data, data[[colour]])
  d <- data.frame(
    label = vapply(
      groups,
      function(g) {
        r <- suppressWarnings(stats::cor(g[[xv]], g[[yv]], method = method, use = "complete.obs"))
        insight::format_value(r, digits = digits)
      },
      character(1),
      USE.NAMES = FALSE
    ),
    group = factor(names(groups), levels = names(groups))
  )
  d$y <- -seq_len(nrow(d))
  p <- ggplot2::ggplot(d, ggplot2::aes(x = 0, y = .data$y, label = .data$label))
  if (is.null(colour)) {
    p <- p + ggplot2::geom_text(size = 5)
  } else {
    p <- p + ggplot2::geom_text(ggplot2::aes(colour = .data$group), size = 5)
  }
  p + ggplot2::scale_x_continuous(breaks = NULL) +
    ggplot2::scale_y_continuous(breaks = NULL, expand = ggplot2::expansion(add = 0.5))
}
