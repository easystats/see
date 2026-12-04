#' Plot method for multicollinearity checks
#'
#' The `plot()` method for the `performance::check_collinearity()` function.
#'
#' @details The plot includes alternative text that reports how many plotted
#' terms fall in each VIF band.
#'
#' If a term with a VIF below 2 has an upper confidence limit that is
#' infinite or above the top of the plot, the plot has a caption. The caption
#' says that the interval formula fails near VIF = 1, and that this is not
#' high collinearity.
#'
#' @inheritParams data_plot
#' @inheritParams plot.see_check_normality
#' @inheritParams print.see_performance_pp_check
#'
#' @return A ggplot2-object.
#'
#' @examples
#' library(performance)
#' m <- lm(mpg ~ wt + cyl + gear + disp, data = mtcars)
#' result <- check_collinearity(m)
#' result
#' plot(result)
#'
#' @export
plot.see_check_collinearity <- function(
  x,
  data = NULL,
  theme = NULL,
  colors = c("#3aaf85", "#1b6ca8", "#cd201f"),
  size_point = 3.5,
  size_line = 0.8,
  size_title = 12,
  size_axis_title = base_size,
  base_size = 10,
  ...
) {
  if (is.null(data)) {
    dat <- insight::compact_list(.retrieve_data(x))
  } else {
    dat <- data
  }

  if (is.null(dat)) {
    return(NULL)
  }

  # handle alias
  dots <- list(...)
  if (!is.null(dots[["linewidth"]])) {
    size_line <- dots[["linewidth"]]
  }

  dat$group <- "low"
  dat$group[dat$VIF >= 5 & dat$VIF < 10] <- "moderate"
  dat$group[dat$VIF >= 10] <- "high"

  dat <- datawizard::data_select(
    dat,
    select = c(
      x = "Term",
      y = "VIF",
      facet = "Component",
      group = "group",
      df = "df"
    ),
    verbose = FALSE
  )

  if (insight::n_unique(dat$facet) <= 1) {
    dat$facet <- NULL
  }

  .plot_diag_vif(
    dat,
    size_point = size_point,
    size_line = size_line,
    size_title = size_title,
    size_axis_title = size_axis_title,
    base_size = base_size,
    theme = theme,
    colors = colors,
    ci_data = attributes(x)$CI,
    is_check_model = FALSE
  )
}


.plot_diag_vif <- function(
  x,
  size_point,
  size_line,
  theme = NULL,
  size_title = 12,
  size_axis_title = 10,
  base_size = 10,
  colors = unname(social_colors(c("green", "blue", "red"))),
  ci_data = NULL,
  is_check_model = FALSE
) {
  theme <- .set_default_theme(
    x,
    theme,
    base_size,
    size_axis_title,
    size_title
  )

  ylim <- ceiling(max(x$y, na.rm = TRUE))
  xlim <- nrow(x)
  if (ylim < 10) {
    ylim <- 10
  }
  # top of the y axis; interval bounds above it are drawn as arrows
  y_top <- ylim * 1.15

  if (is.null(ci_data)) {
    x$VIF_CI_low <- NA_real_
    x$VIF_CI_high <- NA_real_
  } else {
    x <- cbind(x, ci_data)
  }

  # near VIF = 1, the interval formula in performance gives infinite or huge
  # upper bounds, drawn as arrows to the top of the plot, which readers can
  # mistake for high VIF (#399). At the 95% level this happens only below
  # VIF of about 1.1. The cut at 2 leaves out terms with higher VIF, whose
  # intervals can be wide for other reasons at high levels and small n.
  off_top <- x$y < 2 & x$VIF_CI_high > y_top
  caption <- NULL
  if (any(off_top, na.rm = TRUE)) {
    caption <- paste(
      "Some VIF intervals run off the top:",
      "the interval formula fails near VIF = 1. This is not high collinearity.",
      sep = ifelse(is_check_model, "\n", " ")
    )
  }

  # make sure legend is properly sorted
  x$group <- factor(x$group, levels = c("low", "moderate", "high"))
  band_counts <- table(x$group[stats::complete.cases(x[c("x", "y")])])
  alt <- sprintf(
    paste(
      "Collinearity plot. Variance inflation factors are below 5 for %d,",
      "from 5 to under 10 for %d, and 10 or higher for %d of the plotted terms."
    ),
    band_counts[1], band_counts[2], band_counts[3]
  )
  levels(x$group) <- c("Low (< 5)", "Moderate (< 10)", "High (\u2265 10)")
  names(colors) <- c("Low (< 5)", "Moderate (< 10)", "High (\u2265 10)")

  p <- ggplot2::ggplot(x) +
    ggplot2::aes(
      x = .data$x,
      y = .data$y,
      color = .data$group,
      ymin = .data$VIF_CI_low,
      ymax = .data$VIF_CI_high
    ) +
    ggplot2::annotate(
      geom = "rect",
      xmin = -Inf,
      xmax = Inf,
      ymin = 1,
      ymax = 5,
      fill = colors[1],
      color = NA,
      alpha = 0.15
    ) +
    ggplot2::annotate(
      geom = "rect",
      xmin = -Inf,
      xmax = Inf,
      ymin = 5,
      ymax = 10,
      fill = colors[2],
      color = NA,
      alpha = 0.15
    ) +
    ggplot2::annotate(
      geom = "rect",
      xmin = -Inf,
      xmax = Inf,
      ymin = 10,
      ymax = Inf,
      fill = colors[3],
      color = NA,
      alpha = 0.15
    )

  if (!is.null(ci_data)) {
    p <- p +
      ggplot2::geom_linerange(
        linewidth = size_line,
        na.rm = TRUE
      ) +
      ggplot2::geom_segment(
        # which() drops NA and NaN bounds, which would give all-NA rows
        data = x[which(x$VIF_CI_high > y_top), ],
        mapping = aes(
          x = .data$x,
          xend = .data$x,
          y = .data$y,
          yend = .data$VIF_CI_high
        ),
        lineend = "round",
        linejoin = "round",
        arrow = ggplot2::arrow(
          ends = "last",
          type = "closed",
          angle = 20,
          length = ggplot2::unit(0.03, "native")
        ),
        show.legend = FALSE
      )
  }

  p <- p +
    geom_point2(
      size = size_point,
      na.rm = TRUE
    ) +
    ggplot2::labs(
      title = "Collinearity",
      subtitle = "High collinearity (VIF) may inflate parameter uncertainty",
      x = NULL,
      y = if (any(x$df > 1)) {
        if (is_check_model) {
          expression(atop(
            "Variance Inflation",
            "Factor (" *
              plain(GVIF)^{ # nolint: unnecessary_nesting_linter (plotmath grouping)
                1 / plain(df)
              } *
              ", log-scaled)"
          ))
        } else {
          expression(
            "Variance Inflation Factor (" *
              plain(GVIF)^{ # nolint: unnecessary_nesting_linter (plotmath grouping)
                1 / plain(df)
              } *
              ", log-scaled)"
          )
        }
      } else {
        paste(
          "Variance Inflation",
          "Factor (VIF, log-scaled)",
          sep = ifelse(is_check_model, "\n", " ")
        )
      },
      caption = caption,
      alt = alt
    ) +
    ggplot2::scale_color_manual(
      values = colors,
      aesthetics = c("color", "fill"),
      guide = ggplot2::guide_legend(title = NULL)
    ) +
    theme +
    ggplot2::scale_y_continuous(
      limits = c(1, y_top),
      oob = scales::oob_squish,
      trans = "log10",
      # room below VIF = 1, so that points at 1 are not cut in half
      expand = ggplot2::expansion(mult = c(0.06, 0)),
      breaks = scales::log_breaks(n = 7, base = 10)
    ) +
    ggplot2::scale_x_discrete() +
    ggplot2::theme(
      legend.position = "bottom",
      legend.margin = ggplot2::margin(0, 0, 0, 0),
      legend.box.margin = ggplot2::margin(-5, -5, -5, -5)
    )

  if ("facet" %in% colnames(x)) {
    p <- p + ggplot2::facet_wrap(~facet, nrow = 1, scales = "free")
  }

  p
}
