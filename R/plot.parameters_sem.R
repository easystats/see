#' @export
data_plot.parameters_sem <- function(
  x,
  data = NULL,
  component = c("regression", "correlation", "loading", "mean"),
  type = component,
  threshold_coefficient = NULL,
  threshold_p = NULL,
  ci = TRUE,
  ...
) {
  # Compatibility patch
  if (!all(type %in% component)) {
    component <- type
  }

  # Deal with thresholds
  if (is.null(threshold_coefficient)) {
    threshold_coefficient <- min(abs(x$Coefficient)) - 1
  }
  if (is.null(threshold_p)) {
    threshold_p <- 1.1
  }

  # Edge properties
  edges <- as.data.frame(x)
  edges$Coefficient_abs <- abs(x$Coefficient)
  edges$from <- as.character(x$From)
  edges$to <- as.character(x$To)

  # Revert order of arrows for loadings
  # It is the latent factor that manifests itself in the indicators (#95)
  edges[edges$Component == "Loading", "from"] <- as.character(edges[
    edges$Component == "Loading",
    "To"
  ])
  edges[edges$Component == "Loading", "to"] <- as.character(edges[
    edges$Component == "Loading",
    "From"
  ])
  loading_nodes <- unique(edges$from[edges$Component == "Loading"])

  edges <- edges[
    tolower(edges$Component) %in%
      component &
      (edges$Component == "Mean" | edges$from != edges$to) &
      edges$Coefficient_abs >= threshold_coefficient &
      edges$p < threshold_p,
  ]

  if (nrow(edges) == 0L) {
    available <- intersect(
      c("regression", "correlation", "loading", "mean"),
      tolower(x$Component)
    )
    insight::format_error(
      paste0(
        "No paths to plot. The model has no paths of the selected component(s) (",
        toString(component),
        "), or none pass the thresholds. Available components: ",
        toString(available),
        "."
      )
    )
  }

  # The mean paths share a constant node that does not appear in the model.
  mean_node <- NULL
  is_mean <- edges$Component == "Mean"
  if (any(is_mean)) {
    node_names <- unique(c(edges$from[!is_mean], edges$to))
    mean_node <- make.unique(c(node_names, "1"))[length(node_names) + 1L]
    edges$from[is_mean] <- mean_node
  }

  edges$Coefficient_abs <- NULL
  edges$From <- NULL
  edges$To <- NULL

  rownames(edges) <- NULL

  # Labels
  if (ci) {
    edges$Label <- paste0(
      sprintf("%.2f, ", edges$Coefficient),
      attributes(x)$ci * 100,
      "% CI [",
      sprintf("%.2f, %.2f]", edges$CI_low, edges$CI_high)
    )
  } else {
    edges$Label <- sprintf("%.2f", edges$Coefficient)
  }

  # Separate labels
  edges$Label_Regression <- ifelse(
    edges$Component == "Regression",
    edges$Label,
    ""
  )
  edges$Label_Correlation <- ifelse(
    edges$Component == "Correlation",
    edges$Label,
    ""
  )
  edges$Label_Loading <- ifelse(edges$Component == "Loading", edges$Label, "")
  edges <- edges[colSums(!is.na(edges)) > 0L]

  # Identify nodes
  latent_names <- intersect(edges$to[is_mean], loading_nodes)
  if ("loading" %in% type) {
    latent_names <- union(edges$from[edges$Component == "Loading"], latent_names)
  }
  latent_nodes <- data.frame(
    Name = latent_names,
    Latent = rep(TRUE, length(latent_names)),
    stringsAsFactors = FALSE
  )

  manifest_nodes <- data.frame(
    Name = unique(c(edges$from, edges$to)),
    Latent = FALSE,
    stringsAsFactors = FALSE
  )
  manifest_nodes <- manifest_nodes[
    !manifest_nodes$Name %in% latent_nodes$Name,
  ]
  nodes <- rbind(manifest_nodes, latent_nodes)

  dataplot <- list(edges = edges, nodes = nodes)
  attr(dataplot, "mean_node") <- mean_node
  class(dataplot) <- c("data_plot", "see_parameters_sem", class(dataplot))
  dataplot
}


# Plot --------------------------------------------------------------------
#' @param threshold_coefficient Numeric, threshold at which value coefficients will be displayed.
#' @param threshold_p Numeric, threshold at which value p-values will be displayed.
#' @param ci Logical, whether confidence intervals should be added to the plot.
#'
#' @details
#' In SEM plots, `component = "mean"` draws the means and intercepts
#' supplied in `x` as paths from a triangle labelled `1`.
#'
#' @rdname plot.see_parameters_model
#' @export
plot.see_parameters_sem <- function(
  x,
  data = NULL,
  component = c("regression", "correlation", "loading", "mean"),
  type = component,
  threshold_coefficient = NULL,
  threshold_p = NULL,
  ci = TRUE,
  size_point = 22,
  ...
) {
  if (!inherits(x, "data_plot")) {
    x <- data_plot(
      x,
      component = component,
      type = type,
      threshold_coefficient = threshold_coefficient,
      threshold_p = threshold_p,
      ci = ci,
      ...
    )
  }

  if (!requireNamespace("ggraph", quietly = TRUE)) {
    insight::check_if_installed("ggraph")
  }

  if (!requireNamespace("tidygraph", quietly = TRUE)) {
    insight::check_if_installed("tidygraph")
  }

  p <- ggraph::ggraph(tidygraph::tbl_graph(x$nodes, x$edges), ...)

  # Plot Correlations
  if ("correlation" %in% component && "Correlation" %in% x$edges$Component) {
    p <- p +
      ggraph::geom_edge_arc(
        aes(
          alpha = as.numeric(.data$Component == "Correlation"),
          label = .data$Label_Correlation,
          color = .data$Coefficient
        ),
        strength = 0.1,
        label_dodge = unit(2, "mm"),
        linetype = 2,
        angle_calc = "along",
        label_size = 3,
        start_cap = ggraph::circle(12, "mm"),
        end_cap = ggraph::circle(12, "mm")
      )
  }

  # Plot Loadings
  if ("loading" %in% component && "Loading" %in% x$edges$Component) {
    p <- p +
      ggraph::geom_edge_link(
        aes(
          alpha = as.numeric(.data$Component == "Loading"),
          label = .data$Label_Loading,
          color = .data$Coefficient
        ),
        label_dodge = unit(2, "mm"),
        angle_calc = "along",
        edge_width = 0.8,
        label_size = 3,
        arrow = arrow(type = "closed", length = unit(3, "mm")),
        start_cap = ggraph::circle(12, "mm"),
        end_cap = ggraph::circle(12, "mm")
      )
  }

  # Plot regressions and mean paths
  line_components <- intersect(component, c("regression", "mean"))
  if (any(tolower(x$edges$Component) %in% line_components)) {
    p <- p +
      ggraph::geom_edge_link(
        aes(
          alpha = as.numeric(tolower(.data$Component) %in% line_components),
          label = ifelse(
            tolower(.data$Component) %in% line_components,
            .data$Label,
            ""
          ),
          color = .data$Coefficient
        ),
        label_dodge = unit(2, "mm"),
        angle_calc = "along",
        edge_width = 1.2,
        label_size = 3,
        arrow = arrow(type = "closed", length = unit(3, "mm")),
        start_cap = ggraph::circle(12, "mm"),
        end_cap = ggraph::circle(12, "mm")
      )
  }

  mean_node <- attr(x, "mean_node", exact = TRUE)
  p <- p +
    ggraph::geom_node_point(
      aes(
        colour = .data$Latent,
        shape = ifelse(.data$Name %in% mean_node, "Mean", .data$Latent)
      ),
      size = size_point
    ) +
    ggraph::geom_node_text(
      aes(label = ifelse(.data$Name %in% mean_node, "1", .data$Name))
    ) +
    ggraph::scale_edge_colour_gradient2(
      guide = "none",
      high = "#4CAF50",
      mid = "#FFF9C4",
      low = "#E91E63"
    ) +
    scale_alpha(guide = "none", range = c(0, 1)) +
    scale_shape_manual(values = c(`FALSE` = 15, `TRUE` = 19, Mean = 2)) +
    ggraph::scale_edge_alpha(guide = "none", range = c(0, 1)) +
    scale_x_continuous(expand = expansion(c(0.10, 0.10))) +
    scale_y_continuous(expand = expansion(c(0.10, 0.10))) +
    ggraph::theme_graph() +
    theme(legend.position = "none")

  p
}
