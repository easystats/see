#' Plot method for homogeneity of variances checks
#'
#' The `plot()` method for the `performance::check_homogeneity()`
#' function.
#'
#' @inheritParams data_plot
#'
#' @return A ggplot2-object.
#'
#' @details The plot includes alternative text that reports the test and its
#' p-value.
#'
#' @examples
#' library(performance)
#'
#' model <<- lm(len ~ supp + dose, data = ToothGrowth)
#' result <- check_homogeneity(model)
#' result
#' plot(result)
#'
#' @export
plot.see_check_homogeneity <- function(x, data = NULL, ...) {
  if (is.null(data)) {
    model <- .retrieve_data(x)
  } else {
    model <- data
  }

  method <- paste0("Homogeneity of Variance (", attr(x, "method"), ")")
  alt <- .homogeneity_alt_text(x)

  dat <- insight::get_data(model)
  resp <- insight::get_response(model)
  pred <- insight::find_predictors(model, flatten = TRUE)

  if (length(pred) > 1L) {
    l <- lapply(dat[, pred], as.character)
    for (i in pred[1:(length(pred) - 1)]) {
      l[[i]] <- sprintf("%s \u00D7 ", l[[i]])
    }
    x <- do.call(c, l)
    group_labels <- do.call(paste0, l)
    group <- rep(group_labels, each = length(pred))
    resp <- rep(resp, length(pred))
  } else {
    x <- as.character(as.vector(dat[, pred, drop = TRUE]))
    group <- 1
  }

  dat <- data.frame(
    x = x,
    y = resp,
    group = group,
    stringsAsFactors = FALSE
  )

  if (length(pred) > 1L) {
    # group-mean-center response
    dat$y <- dat$y -
      stats::ave(
        dat[["y"]],
        dat[["group"]],
        FUN = mean,
        na.rm = TRUE
      )
    p <- ggplot(
      data = dat,
      aes(x = .data$group, y = .data$y, fill = .data$group)
    ) +
      geom_violin() +
      if (requireNamespace("ggrepel", quietly = TRUE)) {
        ggrepel::geom_label_repel(
          aes(label = .data$group),
          y = 0,
          fill = "white",
          data = data.frame(
            group = unique(dat$group),
            stringsAsFactors = FALSE
          ),
          direction = "y",
          segment.colour = NA,
          max.overlaps = Inf
        )
      } else {
        geom_label(
          aes(label = .data$group),
          y = 0,
          fill = "white",
          data = data.frame(
            group = unique(dat$group),
            stringsAsFactors = FALSE
          )
        )
      }
  } else {
    # group-mean-center response
    dat$y <- dat$y -
      stats::ave(
        dat[["y"]],
        dat[["x"]],
        FUN = mean,
        na.rm = TRUE
      )
    p <- ggplot(data = dat, aes(x = .data$x, y = .data$y, fill = .data$x)) +
      geom_violin() +
      if (requireNamespace("ggrepel", quietly = TRUE)) {
        ggrepel::geom_label_repel(
          aes(label = .data$x),
          y = 0,
          fill = "white",
          data = data.frame(
            x = unique(dat$x),
            stringsAsFactors = FALSE
          ),
          direction = "y",
          segment.colour = NA,
          max.overlaps = Inf
        )
      } else {
        geom_label(
          aes(label = .data$x),
          y = 0,
          fill = "white",
          data = data.frame(
            x = unique(dat$x),
            stringsAsFactors = FALSE
          )
        )
      }
  }

  p <- p +
    scale_fill_flat_d() +
    scale_x_discrete(labels = NULL) +
    theme_modern(
      base_size = 12,
      plot.title.space = 3,
      axis.title.space = 5
    ) +
    guides(fill = "none") +
    labs(
      x = NULL,
      y = paste0(insight::find_response(model), "\n(group mean-centered)"),
      title = method,
      subtitle = "Groups should be evenly spread"
    ) +
    theme(plot.title.position = "plot")

  .add_alt_text(p, alt)
}


.homogeneity_alt_text <- function(x) {
  alt <- "Violin plots of the group mean-centered response for each group."
  p <- suppressWarnings(as.numeric(x))[1]
  if (is.na(p)) {
    return(alt)
  }
  sprintf(
    "%s The %s has %s, so %s.",
    alt,
    attr(x, "method"),
    .alt_p(p),
    if (p < 0.05) {
      "the variances differ between groups"
    } else {
      "the variances are consistent with homogeneity"
    }
  )
}


.plot_diag_homogeneity <- function(
  x,
  size_point,
  size_line,
  alpha_level = 0.2,
  theme = NULL,
  size_title = 12,
  size_axis_title = 10,
  base_size = 10,
  colors = unname(social_colors(c("green", "blue", "red"))),
  alpha_dot = 0.8,
  show_dots = TRUE,
  show_ci = TRUE,
  show_smooth = TRUE,
  maximum_dots = 2000,
  ...
) {
  theme <- .set_default_theme(
    x,
    theme,
    base_size,
    size_axis_title,
    size_title,
    default_theme = ggplot2::theme_grey()
  )

  # Sample data if too large for performance (issue #420)
  # cell means are computed from all rows, only the dots are downsampled
  full_data <- x
  x <- .sample_for_plot(x, maximum_dots = maximum_dots, ...)

  p <- ggplot2::ggplot(x, ggplot2::aes(x = .data$x, .data$y))

  if (isTRUE(show_dots)) {
    p <- p +
      geom_point2(
        colour = colors[2],
        size = size_point,
        alpha = alpha_dot
      )
  }

  p +
    .smoother_or_cell_means(
      full_data,
      size_point = size_point,
      size_line = size_line,
      alpha_level = alpha_level,
      colour = colors[1],
      show_ci = show_ci,
      show_smooth = show_smooth
    ) +
    ggplot2::labs(
      title = "Homogeneity of Variance",
      subtitle = if (isTRUE(show_smooth)) {
        "Reference line should be flat and horizontal"
      } else {
        "Spread of residuals should not change across fitted values"
      },
      y = expression(sqrt("|Std. residuals|")),
      x = "Fitted values"
    ) +
    theme
}
