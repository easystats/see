#' Plot method for checking model assumptions
#'
#' The `plot()` method for the `performance::check_model()` function.
#' Diagnostic plots for regression models.
#'
#' @inheritParams print.see_performance_pp_check
#' @inheritParams data_plot
#' @inheritParams plots
#' @param show_smooth Logical, if `FALSE`, no trend line is drawn in the
#'   Linearity, Homogeneity of Variance and Influential Observations panels.
#'   This turns off the LOESS smoother and, for models whose fitted values take
#'   only a few distinct values, the cell means with their line and error bars.
#'   If `NULL` (default), the value stored in the `check_model()` object is
#'   used, and `TRUE` if there is none. The binned residuals panel is not
#'   affected.
#'
#' @return A patchwork object of the panels, or a list of ggplot2-objects if
#'   `panel = FALSE`. The patchwork object is not drawn when it is returned,
#'   so it can be extended, for example with `plot(check_model(model)) &
#'   theme_bw()`. Printing it draws the panels.
#'
#' @seealso See also the vignette about
#'   [`check_model()`](https://easystats.github.io/performance/articles/check_model.html).
#'
#' @details
#' Larger models (with many observations) may take a longer time to render.
#' Thus, the number of data points is limited to 2000 by default. Use
#' `plot(check_model(), maximum_dots = <number>)` (or
#' `check_model(maximum_dots = <number>)`) to define the number of data points
#' that should be shown in the plots.
#'
#' If a row or column of panels gets less than one inch of plot area on the
#' current graphics device, a message gives the device size at which the
#' panels fit. Use a larger plot window or figure, or
#' `check_model(model, panel = FALSE)`.
#'
#' @examplesIf require("patchwork") && FALSE
#' library(performance)
#'
#' model <- lm(qsec ~ drat + wt, data = mtcars)
#' plot(check_model(model))
#'
#' @export
plot.see_check_model <- function(
  x,
  theme = NULL,
  colors = NULL,
  type = c("density", "discrete_dots", "discrete_interval", "discrete_both"),
  n_columns = 2,
  show_smooth = NULL,
  ...
) {
  # Initialize an empty list to store the individual ggplot objects
  p <- list()
  dots <- list(...)

  # 1. Extract arguments and settings ------------------------------------------
  # Read graphical parameters and model information stored as attributes in 'x'
  panel <- .default_value(x, "panel", TRUE)
  check <- .default_value(x, "check", "all")
  size_point <- .default_value(x, "dot_size", 2)
  size_line <- .default_value(x, "line_size", 0.8)
  show_labels <- .default_value(x, "show_labels", TRUE)
  size_text <- .default_value(x, "text_size")
  base_size <- .default_value(x, "base_size", 10)
  size_axis_title <- .default_value(x, "axis_title_size", base_size)
  size_title <- .default_value(x, "title_size", 12)
  alpha_level <- .default_value(x, "alpha", 0.2)
  alpha_dot <- .default_value(x, "alpha_dot", 0.8)
  show_dots <- .default_value(x, "show_dots", TRUE)
  show_smooth <- show_smooth %||% .default_value(x, "show_smooth", TRUE)
  .check_show_smooth(show_smooth)
  ppc_range <- .default_value(x, "ppc_range")

  # handle alias
  if (!is.null(dots[["linewidth"]])) {
    size_line <- dots[["linewidth"]]
  }

  # Check for Confidence Intervals: Backwards compatibility for older package
  # versions
  show_ci <- !isFALSE(attr(x, "show_ci"))

  detrend <- .default_value(x, "detrend", TRUE)
  model_info <- .default_value(x, "model_info")
  overdisp_type <- attr(x, "overdisp_type")
  plot_type <- attr(x, "type")
  model_class <- attr(x, "model_class")
  max_dots <- .default_value(x, "maximum_dots")

  # Override maximum dots if provided directly via '...'
  if (is.null(max_dots) && !is.null(dots$maximum_dots)) {
    max_dots <- dots$maximum_dots
  }

  # Resolve the 'type' argument based on inputs and defaults
  if (
    missing(type) &&
      !is.null(plot_type) &&
      plot_type %in%
        c("density", "discrete_dots", "discrete_interval", "discrete_both")
  ) {
    type <- plot_type
  } else {
    type <- match.arg(type)
  }

  # 2. Set default values ------------------------------------------------------
  theme <- .set_default_theme(
    x,
    theme,
    base_size,
    size_axis_title,
    size_title
  )

  if (is.null(colors)) {
    colors <- .default_value(x, "colors", c("#3aaf85", "#1b6ca8", "#cd201f"))
  }
  colors <- unname(colors)

  # 3. Build plot panels -------------------------------------------------------

  # Define common arguments for plot functions to ensure consistency
  common_args <- list(
    theme = theme,
    base_size = base_size,
    size_title = size_title,
    size_axis_title = size_axis_title,
    size_point = size_point,
    size_line = size_line
  )

  # Each block below checks if the specific diagnostic test is requested in 'check'
  # and if the corresponding data exists in 'x'. If so, it generates the plot.

  # Posterior Predictive Check
  if (.should_plot(x, check, "PP_CHECK", "pp_check")) {
    x$NORM <- NULL # Prevent duplicate normality plotting if PP_CHECK is used
    fun_args <- c(
      list(x$PP_CHECK),
      common_args,
      list(
        type = type,
        check_model = TRUE,
        adjust_legend = TRUE,
        colors = colors[1:2],
        x_limits = ppc_range
      )
    )
    p$PP_CHECK <- do.call(plot.see_performance_pp_check, fun_args)
  }

  # Non-Constant Error Variance (Linearity/Homoscedasticity)
  if (.should_plot(x, check, "NCV", c("ncv", "linearity"))) {
    fun_args <- c(
      list(x$NCV),
      common_args,
      list(
        alpha_level = alpha_level,
        colors = colors,
        alpha_dot = alpha_dot,
        show_dots = show_dots,
        show_ci = show_ci,
        show_smooth = show_smooth,
        maximum_dots = max_dots
      )
    )
    p$NCV <- do.call(.plot_diag_linearity, fun_args)
  }

  # Binned Residuals
  if (.should_plot(x, check, "BINNED_RESID", "binned_residuals")) {
    fun_args <- c(
      list(x$BINNED_RESID),
      common_args,
      list(
        colors = colors[c(2, 3, 1)],
        adjust_legend = TRUE,
        check_model = TRUE,
        show_dots = show_dots
      )
    )
    p$BINNED_RESID <- do.call(plot.see_binned_residuals, fun_args)
  }

  # Overdispersion
  if (.should_plot(x, check, "OVERDISPERSION", "overdispersion")) {
    fun_args <- c(
      list(x$OVERDISPERSION),
      common_args,
      list(colors = colors[c(1, 2)], type = overdisp_type)
    )
    p$OVERDISPERSION <- do.call(.plot_diag_overdispersion, fun_args)
  }

  # Homogeneity of Variance
  if (.should_plot(x, check, "HOMOGENEITY", "homogeneity")) {
    fun_args <- c(
      list(x$HOMOGENEITY),
      common_args,
      list(
        alpha_level = alpha_level,
        colors = colors,
        alpha_dot = alpha_dot,
        show_dots = show_dots,
        show_ci = show_ci,
        show_smooth = show_smooth,
        maximum_dots = max_dots
      )
    )
    p$HOMOGENEITY <- do.call(.plot_diag_homogeneity, fun_args)
  }

  # Influential Observations (Outliers)
  if (.should_plot(x, check, "INFLUENTIAL", c("outliers", "influential"))) {
    fun_args <- c(
      list(x$INFLUENTIAL),
      common_args,
      list(
        show_labels = show_labels,
        size_text = size_text,
        colors = colors,
        alpha_dot = alpha_dot,
        show_dots = show_dots,
        show_smooth = show_smooth,
        maximum_dots = max_dots
      )
    )
    p$OUTLIERS <- do.call(.plot_diag_outliers_dots, fun_args)
  } else if (
    .should_plot(x, check, "OUTLIERS", c("outliers", "influential")) &&
      identical(attr(x$OUTLIERS, "method", exact = TRUE), "pareto")
  ) {
    # Bayesian models without a frequentist counterpart: Pareto k values
    fun_args <- c(
      list(x$OUTLIERS),
      common_args,
      list(
        show_labels = show_labels,
        size_text = size_text,
        colors = colors,
        alpha_dot = alpha_dot,
        show_dots = show_dots,
        maximum_dots = max_dots
      )
    )
    p$OUTLIERS <- do.call(.plot_diag_outliers_pareto, fun_args)
  }

  # Variance Inflation Factor (Multicollinearity)
  if (.should_plot(x, check, "VIF", "vif")) {
    fun_args <- c(
      list(x$VIF),
      common_args,
      list(
        colors = colors,
        ci_data = attributes(x$VIF)$CI,
        is_check_model = TRUE
      )
    )
    fun_args$size_point <- 1.5 * fun_args$size_point
    p$VIF <- do.call(.plot_diag_vif, fun_args)
  }

  # Quantile-Quantile (QQ) Plot for Residuals
  if (.should_plot(x, check, "QQ", "qq")) {
    fun_args <- c(
      list(x$QQ),
      common_args,
      list(
        alpha_dot = alpha_dot,
        colors = colors,
        detrend = detrend
      )
    )
    # Check if object is from simulated residuals (e.g., DHARMa)
    if (inherits(x$QQ, "performance_simres")) {
      fun_args$size_point <- 0.9 * fun_args$size_point
      fun_args$alpha <- alpha_level
      p$QQ <- do.call(plot, fun_args)
    } else {
      fun_args <- c(
        fun_args,
        list(
          alpha_level = alpha_level,
          show_dots = TRUE, # qq-plots w/o dots makes no sense
          model_info = model_info,
          model_class = model_class,
          maximum_dots = max_dots
        )
      )
      p$QQ <- do.call(.plot_diag_qq, fun_args)
    }
  }

  # Normality of Residuals
  if (.should_plot(x, check, "NORM", "normality")) {
    fun_args <- c(
      list(x$NORM),
      common_args,
      list(alpha_level = alpha_level, colors = colors)
    )
    p$NORM <- do.call(.plot_diag_norm, fun_args)
  }

  # Random Effects QQ Plot
  if (.should_plot(x, check, "REQQ", "reqq")) {
    fun_args <- c(
      list(x$REQQ),
      common_args,
      list(
        alpha_level = alpha_level,
        colors = colors,
        alpha_dot = alpha_dot,
        show_dots = TRUE, # qq-plots w/o dots makes no sense
        maximum_dots = max_dots
      )
    )
    ps <- do.call(.plot_diag_reqq, fun_args)
    # Append all random effects plots to the main list
    p <- c(p, ps)
  }

  # 4. Finalizing and returning the output -------------------------------------
  # If requested, combine into a single patchwork grid
  if (panel) {
    pw <- plots(p, n_columns = n_columns)
    pw <- .as_see_panel(pw, "see_check_model_panel")
    pw
  } else {
    p
  }
}


# Tell the user when the panel grid just drawn is too small for the device.
# Reads the patchwork gtable from grid's display list, so the plots are not
# built a second time. Gives no message when the grid can't be read.
.check_panel_size <- function(min_size = 1) {
  if (.is_ark_shadow_device()) {
    return(invisible(NULL))
  }
  sizes <- tryCatch(.panel_sizes(), error = function(e) NULL)
  if (is.null(sizes) || !is.finite(sizes$row) || !is.finite(sizes$column)) {
    return(invisible(NULL))
  }
  too_low <- sizes$row < min_size
  too_narrow <- sizes$column < min_size
  if (!too_low && !too_narrow) {
    return(invisible(NULL))
  }

  # device size at which the smallest row (column) gets `min_size` inches,
  # rounded up to half an inch
  need <- function(fixed, weights) {
    ceiling(2 * (fixed + min_size * sum(weights) / min(weights))) / 2
  }
  need_height <- need(sizes$fixed_height, sizes$row_weights)
  need_width <- need(sizes$fixed_width, sizes$column_weights)

  small <- c(
    if (too_low) {
      sprintf("each row gets %.2f inches of plot height", max(0, sizes$row))
    },
    if (too_narrow) {
      sprintf(
        "each column gets %.2f inches of plot width",
        max(0, sizes$column)
      )
    }
  )
  if (isTRUE(getOption("knitr.in.progress"))) {
    chunk <- c(
      if (too_low) sprintf("`fig.height` to at least %g", need_height),
      if (too_narrow) sprintf("`fig.width` to at least %g", need_width)
    )
    quarto <- c(if (too_low) "`fig-height`", if (too_narrow) "`fig-width`")
    advice <- sprintf(
      "Set the chunk %s %s (%s in Quarto)",
      if (length(chunk) > 1) "options" else "option",
      paste(chunk, collapse = " and "),
      paste(quarto, collapse = " and ")
    )
  } else {
    fits <- c(
      if (too_low) sprintf("%g inches tall", need_height),
      if (too_narrow) sprintf("%g inches wide", need_width)
    )
    advice <- sprintf(
      "Make the plot window or device at least %s",
      paste(fits, collapse = " and ")
    )
  }

  insight::format_alert(
    sprintf(
      "The check_model() panels are too small for this %g x %g inches device: %s.",
      round(sizes$device[1], 1),
      round(sizes$device[2], 1),
      paste(small, collapse = " and ")
    ),
    sprintf(
      "%s, or plot each check on its own with `plot(check_model(model, panel = FALSE))`.",
      advice
    )
  )
  invisible(NULL)
}


# Positron's R kernel (ark) draws on a hidden device of 480 x 480 px, not on
# the Plots pane, so dev.size() doesn't give the size the user sees. ark fixed
# this in posit-dev/ark#1476, but Positron notebooks keep the 480 x 480
# device. Skip only that size, so the check works once dev.size() gives the
# pane size.
.is_ark_shadow_device <- function() {
  if (!identical(.device_name(), ".ark.graphics.device")) {
    return(FALSE)
  }
  pixels <- .device_pixels()
  length(pixels) == 2 && all(round(pixels) == 480)
}

# Small wrappers, so tests can mock the device
.device_name <- function() {
  names(grDevices::dev.cur())
}

.device_pixels <- function() {
  grDevices::dev.size("px")
}


# Plot area (inches) of the smallest row and column of the patchwork just
# drawn on the current device, or NULL if it can't be found.
.panel_sizes <- function() {
  drawn <- grid::grid.ls(recursive = FALSE, print = FALSE)$name
  grid_table <- NULL
  for (name in rev(drawn)) {
    grob <- grid::grid.get(name)
    if (inherits(grob, "gtable_patchwork")) {
      grid_table <- grob
      break
    }
  }
  if (is.null(grid_table)) {
    return(NULL)
  }

  device <- grDevices::dev.size("in")
  heights <- grid_table$heights
  widths <- grid_table$widths
  free_rows <- grid::unitType(heights) == "null"
  free_columns <- grid::unitType(widths) == "null"
  if (!any(free_rows) || !any(free_columns)) {
    return(NULL)
  }
  row_weights <- as.numeric(heights[free_rows])
  column_weights <- as.numeric(widths[free_columns])
  if (min(row_weights) <= 0 || min(column_weights) <= 0) {
    return(NULL)
  }

  fixed_height <- grid::convertHeight(
    sum(heights[!free_rows]),
    "in",
    valueOnly = TRUE
  )
  fixed_width <- grid::convertWidth(
    sum(widths[!free_columns]),
    "in",
    valueOnly = TRUE
  )

  list(
    device = device,
    fixed_height = fixed_height,
    fixed_width = fixed_width,
    row_weights = row_weights,
    column_weights = column_weights,
    row = (device[2] - fixed_height) * min(row_weights) / sum(row_weights),
    column = (device[1] - fixed_width) *
      min(column_weights) /
      sum(column_weights)
  )
}


.check_show_smooth <- function(show_smooth) {
  if (!isTRUE(show_smooth) && !isFALSE(show_smooth)) {
    insight::format_error("`show_smooth` must be either `TRUE` or `FALSE`.")
  }
}


.should_plot <- function(x, check, component, triggers) {
  component %in%
    names(x) &&
    !is.null(x[[component]]) &&
    any(c(triggers, "all") %in% check)
}


# Helper function to plot linearity diagnostic
.plot_diag_linearity <- function(
  x,
  size_point,
  size_line,
  size_axis_title = 10,
  size_title = 12,
  alpha_level = 0.2,
  theme = NULL,
  base_size = 10,
  colors = unname(social_colors(c("green", "blue", "red"))),
  alpha_dot = 0.8,
  show_dots = TRUE,
  show_ci = TRUE,
  show_smooth = TRUE,
  maximum_dots = 2000,
  ...
) {
  # Standardize the theme
  theme <- .set_default_theme(
    x,
    theme,
    base_size,
    size_axis_title,
    size_title,
    default_theme = ggplot2::theme_grey()
  )

  # Downsample data if it exceeds the maximum dots threshold (for rendering
  # performance) (issue #420)
  # cell means are computed from all rows, only the dots are downsampled
  full_data <- x
  x <- .sample_for_plot(x, maximum_dots = maximum_dots, ...)

  # Base plot initialization
  p <- ggplot2::ggplot(x, ggplot2::aes(x = .data$x, y = .data$y))

  # Conditionally add raw data points
  if (isTRUE(show_dots)) {
    p <- p +
      geom_point2(
        colour = colors[2],
        size = size_point,
        alpha = alpha_dot
      )
  }

  # Add smoother (or cell means, if fitted values take only a few distinct
  # values, see issue #464), reference line, labels, and theme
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
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed") +
    ggplot2::labs(
      x = "Fitted values",
      y = "Residuals",
      title = "Linearity",
      subtitle = if (isTRUE(show_smooth)) {
        "Reference line should be flat and horizontal"
      } else {
        "Residuals should spread evenly around zero"
      }
    ) +
    theme
}


# Helper to group fitted values into cells. Fitted values of the same cell may
# differ by floating point noise, so values are rounded to 8 digits relative to
# the largest absolute value. Rounding relative to each value (`signif()`)
# would keep the noise of cells whose fitted value is close to zero (#464)
.cell_keys <- function(x) {
  max_abs <- max(abs(x), na.rm = TRUE)
  if (!is.finite(max_abs) || max_abs == 0) {
    return(x)
  }
  round(x / max_abs, 8)
}


# Helper to check whether fitted values take only a few distinct values, e.g.
# for models with only categorical predictors (one value per cell). The limit
# of 10 values follows the suggestion in #431, and requiring at least two
# observations per value on average keeps small models with continuous
# predictors on the LOESS smoother. The outlier plot uses a stricter limit of
# 30 values (#437), because there no cell means replace the smoother (#464)
.few_unique_values <- function(x, max_unique = 10) {
  x <- x[!is.na(x)]
  n_unique <- insight::n_unique(.cell_keys(x))
  n_unique <= max_unique && n_unique <= length(x) / 2
}


# Helper to draw a LOESS smoother, or, for few distinct fitted values, the
# cell means of y joined by a line. A LOESS fit over only a few distinct
# x-values is close to singular and can bend far outside the data (issue #464)
# `x` holds all rows, before downsampling, so cell means and intervals include
# every observation. The LOESS smoother uses the (downsampled) plot data.
.smoother_or_cell_means <- function(
  x,
  size_point,
  size_line,
  alpha_level = 0.2,
  colour = "#3aaf85",
  show_ci = TRUE,
  show_smooth = TRUE
) {
  # no trend line at all, if the user turned it off
  if (!isTRUE(show_smooth)) {
    return(NULL)
  }

  x <- x[stats::complete.cases(x[c("x", "y")]), ]

  if (!.few_unique_values(x$x)) {
    return(ggplot2::geom_smooth(
      method = "loess",
      se = show_ci,
      formula = y ~ x,
      alpha = alpha_level,
      linewidth = size_line,
      colour = colour
    ))
  }

  cells <- .cell_keys(x$x)
  n <- as.vector(tapply(x$y, cells, length))
  cell_means <- data.frame(
    x = as.vector(tapply(x$x, cells, mean)),
    y = as.vector(tapply(x$y, cells, mean)),
    n = n
  )

  layers <- list()
  if (isTRUE(show_ci)) {
    # no confidence interval for cells with only one observation
    ci_data <- cell_means[n > 1, , drop = FALSE]
    if (nrow(ci_data) > 0) {
      se <- as.vector(tapply(x$y, cells, stats::sd))[n > 1] / sqrt(ci_data$n)
      t_crit <- stats::qt(0.975, df = ci_data$n - 1)
      ci_data$ymin <- ci_data$y - t_crit * se
      ci_data$ymax <- ci_data$y + t_crit * se
      errorbar_args <- list(
        data = ci_data,
        mapping = ggplot2::aes(
          x = .data$x,
          ymin = .data$ymin,
          ymax = .data$ymax
        ),
        linewidth = size_line,
        colour = colour,
        inherit.aes = FALSE
      )
      # error bars should not overlap neighbouring cells. For a single cell,
      # ggplot2's default width is used
      if (nrow(cell_means) > 1) {
        cell_x <- sort(cell_means$x)
        errorbar_args$width <- min(
          0.05 * diff(range(cell_x)),
          0.5 * min(diff(cell_x))
        )
      }
      layers <- c(
        layers,
        list(do.call(ggplot2::geom_errorbar, errorbar_args))
      )
    }
  }

  c(
    layers,
    list(
      ggplot2::geom_line(
        data = cell_means,
        ggplot2::aes(x = .data$x, y = .data$y),
        linewidth = size_line,
        colour = colour,
        inherit.aes = FALSE
      ),
      ggplot2::geom_point(
        data = cell_means,
        ggplot2::aes(x = .data$x, y = .data$y),
        size = 2 * size_point,
        colour = colour,
        inherit.aes = FALSE
      )
    )
  )
}
