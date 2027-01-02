#' @export
print.see_check_model <- function(
  x,
  style = NULL,
  colors = NULL,
  type = "density",
  n_columns = 2,
  ...
) {
  # set default - we need to evaluate "type" here, because when it's passed
  # to plot(), "type" is no longer recognized as "missing()"
  plot_type <- attr(x, "type")

  if (
    missing(type) &&
      !is.null(plot_type) &&
      plot_type %in%
        c("density", "discrete_dots", "discrete_interval", "discrete_both")
  ) {
    type <- plot_type
  } else {
    type <- insight::validate_argument(
      type,
      c("density", "discrete_dots", "discrete_interval", "discrete_both")
    )
  }

  pw <- suppressWarnings(suppressMessages(graphics::plot(
    x,
    style = style,
    colors = colors,
    type = type,
    n_columns = n_columns,
    ...
  )))
  # plot() returns the panels without drawing them
  if (inherits(pw, "see_panel")) {
    suppressWarnings(suppressMessages(print(pw)))
  }
  # the size message is muted above, so check again
  if (isTRUE(.default_value(x, "panel", TRUE))) {
    .check_panel_size()
  }
  invisible(x)
}
