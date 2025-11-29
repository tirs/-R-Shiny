# ============================================================================
# QUANTUM ANALYTICS - Plot Themes and Visualization Utilities
# Custom themes for ggplot2, plotly, and ggiraph
# ============================================================================

library(ggplot2)
library(plotly)
library(scales)
library(viridis)

# ============================================================================
# Color Palettes
# ============================================================================

quantum_colors <- list(
  primary = "#6366f1",
  secondary = "#818cf8",
  accent = "#06b6d4",
  success = "#10b981",
  warning = "#f59e0b",
  danger = "#ef4444",
  info = "#3b82f6",
  
  # Background colors
  bg_dark = "#0a0a0f",
  bg_card = "rgba(20, 20, 35, 0.6)",
  bg_light = "rgba(255, 255, 255, 0.05)",
  
  # Text colors
  text_primary = "#e8e8e8",
  text_secondary = "rgba(255, 255, 255, 0.7)",
  text_muted = "rgba(255, 255, 255, 0.4)",
  
  # Grid/Border colors
  grid = "rgba(255, 255, 255, 0.05)",
  border = "rgba(255, 255, 255, 0.08)"
)

#' Get Quantum color palette for discrete scales
#' @param n integer, number of colors needed
#' @return character vector of hex colors
quantum_palette <- function(n = 6) {
  base_colors <- c(
    "#6366f1",  # Indigo
    "#06b6d4",  # Cyan
    "#10b981",  # Emerald
    "#f59e0b",  # Amber
    "#ef4444",  # Red
    "#8b5cf6",  # Purple
    "#ec4899",  # Pink
    "#14b8a6",  # Teal
    "#f97316",  # Orange
    "#84cc16"   # Lime
  )
  
  if (n <= length(base_colors)) {
    return(base_colors[1:n])
  } else {
    return(colorRampPalette(base_colors)(n))
  }
}

#' Get sequential gradient palette
#' @param n integer, number of colors
#' @param direction character, "asc" or "desc"
#' @return character vector of hex colors
quantum_gradient <- function(n = 100, direction = "asc") {
  colors <- colorRampPalette(c("#1a1a2e", "#6366f1", "#818cf8", "#a5b4fc"))(n)
  if (direction == "desc") rev(colors) else colors
}

#' Get diverging palette
#' @param n integer, number of colors
#' @return character vector of hex colors
quantum_diverging <- function(n = 11) {
  colorRampPalette(c("#ef4444", "#fbbf24", "#0a0a0f", "#34d399", "#10b981"))(n)
}

# ============================================================================
# ggplot2 Theme
# ============================================================================

#' Quantum dark theme for ggplot2
#' @return ggplot2 theme object
theme_quantum <- function(base_size = 12, base_family = "sans") {
  
  theme_minimal(base_size = base_size, base_family = base_family) %+replace%
    
    theme(
      # Plot background
      plot.background = element_rect(fill = "transparent", color = NA),
      panel.background = element_rect(fill = "transparent", color = NA),
      
      # Grid lines
      panel.grid.major = element_line(color = "rgba(255, 255, 255, 0.05)", linewidth = 0.3),
      panel.grid.minor = element_blank(),
      
      # Axis styling
      axis.line = element_line(color = "rgba(255, 255, 255, 0.1)", linewidth = 0.5),
      axis.ticks = element_line(color = "rgba(255, 255, 255, 0.1)", linewidth = 0.3),
      axis.text = element_text(color = "rgba(255, 255, 255, 0.7)", size = rel(0.85)),
      axis.title = element_text(color = "rgba(255, 255, 255, 0.8)", size = rel(0.95), 
                                face = "bold", margin = margin(t = 10, r = 10)),
      
      # Title styling
      plot.title = element_text(
        color = "#e8e8e8",
        size = rel(1.3),
        face = "bold",
        hjust = 0,
        margin = margin(b = 15)
      ),
      plot.subtitle = element_text(
        color = "rgba(255, 255, 255, 0.6)",
        size = rel(0.95),
        hjust = 0,
        margin = margin(b = 20)
      ),
      plot.caption = element_text(
        color = "rgba(255, 255, 255, 0.4)",
        size = rel(0.75),
        hjust = 1,
        margin = margin(t = 15)
      ),
      
      # Legend styling
      legend.background = element_rect(fill = "transparent", color = NA),
      legend.key = element_rect(fill = "transparent", color = NA),
      legend.text = element_text(color = "rgba(255, 255, 255, 0.7)", size = rel(0.85)),
      legend.title = element_text(color = "rgba(255, 255, 255, 0.8)", size = rel(0.9), face = "bold"),
      legend.position = "bottom",
      
      # Facet styling
      strip.background = element_rect(fill = "rgba(99, 102, 241, 0.1)", color = NA),
      strip.text = element_text(
        color = "#a5b4fc",
        size = rel(0.9),
        face = "bold",
        margin = margin(5, 5, 5, 5)
      ),
      
      # Panel spacing
      panel.spacing = unit(1.5, "lines"),
      
      # Plot margins
      plot.margin = margin(15, 15, 15, 15)
    )
}

#' Quantum theme variant without axes (for pie charts, etc.)
#' @return ggplot2 theme object
theme_quantum_void <- function(base_size = 12, base_family = "sans") {
  theme_quantum(base_size, base_family) %+replace%
    theme(
      axis.line = element_blank(),
      axis.text = element_blank(),
      axis.ticks = element_blank(),
      axis.title = element_blank(),
      panel.grid = element_blank()
    )
}

# ============================================================================
# ggplot2 Scale Functions
# ============================================================================

#' Discrete color scale for Quantum theme
#' @param ... additional arguments passed to scale_color_manual
#' @return ggplot2 scale object
scale_color_quantum <- function(...) {
  scale_color_manual(values = quantum_palette(10), ...)
}

#' Discrete fill scale for Quantum theme
#' @param ... additional arguments passed to scale_fill_manual
#' @return ggplot2 scale object
scale_fill_quantum <- function(...) {
  scale_fill_manual(values = quantum_palette(10), ...)
}

#' Continuous color scale for Quantum theme
#' @param ... additional arguments
#' @return ggplot2 scale object
scale_color_quantum_c <- function(...) {
  scale_color_gradientn(colors = quantum_gradient(100), ...)
}

#' Continuous fill scale for Quantum theme
#' @param ... additional arguments
#' @return ggplot2 scale object
scale_fill_quantum_c <- function(...) {
  scale_fill_gradientn(colors = quantum_gradient(100), ...)
}

# ============================================================================
# Plotly Layout Configuration
# ============================================================================

#' Get Plotly layout configuration for Quantum theme
#' @param title character, plot title
#' @param showlegend logical, show legend
#' @param height numeric, plot height in pixels
#' @return list of layout options
plotly_quantum_layout <- function(title = NULL, showlegend = TRUE, height = 400) {
  list(
    title = list(
      text = title,
      font = list(
        family = "Orbitron, sans-serif",
        size = 16,
        color = "#e8e8e8"
      ),
      x = 0,
      xanchor = "left"
    ),
    
    paper_bgcolor = "transparent",
    plot_bgcolor = "transparent",
    
    font = list(
      family = "Space Grotesk, sans-serif",
      color = "rgba(255, 255, 255, 0.7)"
    ),
    
    xaxis = list(
      gridcolor = "rgba(255, 255, 255, 0.05)",
      linecolor = "rgba(255, 255, 255, 0.1)",
      tickfont = list(size = 11),
      zeroline = FALSE,
      showgrid = TRUE
    ),
    
    yaxis = list(
      gridcolor = "rgba(255, 255, 255, 0.05)",
      linecolor = "rgba(255, 255, 255, 0.1)",
      tickfont = list(size = 11),
      zeroline = FALSE,
      showgrid = TRUE
    ),
    
    legend = list(
      font = list(size = 11, color = "rgba(255, 255, 255, 0.7)"),
      bgcolor = "transparent",
      borderwidth = 0,
      orientation = "h",
      x = 0.5,
      xanchor = "center",
      y = -0.15
    ),
    
    showlegend = showlegend,
    height = height,
    
    margin = list(l = 60, r = 30, t = 60, b = 60),
    
    hoverlabel = list(
      bgcolor = "rgba(20, 20, 35, 0.95)",
      bordercolor = "rgba(99, 102, 241, 0.5)",
      font = list(
        family = "Space Grotesk, sans-serif",
        color = "white",
        size = 12
      )
    ),
    
    modebar = list(
      bgcolor = "transparent",
      color = "rgba(255, 255, 255, 0.5)",
      activecolor = "#6366f1"
    )
  )
}

#' Apply Quantum theme to a plotly object
#' @param p plotly object
#' @param title character, plot title
#' @param height numeric, plot height
#' @return styled plotly object
apply_quantum_theme <- function(p, title = NULL, height = 400) {
  layout_config <- plotly_quantum_layout(title, height = height)
  p %>% layout(
    title = layout_config$title,
    paper_bgcolor = layout_config$paper_bgcolor,
    plot_bgcolor = layout_config$plot_bgcolor,
    font = layout_config$font,
    xaxis = layout_config$xaxis,
    yaxis = layout_config$yaxis,
    legend = layout_config$legend,
    showlegend = layout_config$showlegend,
    margin = layout_config$margin,
    hoverlabel = layout_config$hoverlabel
  ) %>%
    config(
      displayModeBar = TRUE,
      modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d"),
      displaylogo = FALSE
    )
}

# ============================================================================
# Chart Creation Utilities
# ============================================================================

#' Create a styled line chart with Plotly
#' @param data data.frame or data.table
#' @param x character, x-axis column name
#' @param y character, y-axis column name(s)
#' @param title character, chart title
#' @param colors character vector, line colors
#' @return plotly object
quantum_line_chart <- function(data, x, y, title = NULL, colors = NULL) {
  
  if (is.null(colors)) colors <- quantum_palette(length(y))
  
  p <- plot_ly(data, x = as.formula(paste0("~", x)))
  
  for (i in seq_along(y)) {
    p <- p %>% add_trace(
      y = as.formula(paste0("~", y[i])),
      name = y[i],
      type = "scatter",
      mode = "lines",
      line = list(
        color = colors[i],
        width = 2.5,
        shape = "spline"
      ),
      fill = if (length(y) == 1) "tozeroy" else "none",
      fillcolor = if (length(y) == 1) paste0(colors[i], "20") else NULL
    )
  }
  
  apply_quantum_theme(p, title)
}

#' Create a styled bar chart with Plotly
#' @param data data.frame or data.table
#' @param x character, x-axis column name
#' @param y character, y-axis column name
#' @param title character, chart title
#' @param orientation character, "v" or "h"
#' @return plotly object
quantum_bar_chart <- function(data, x, y, title = NULL, orientation = "v") {
  
  colors <- quantum_gradient(nrow(data))
  
  if (orientation == "h") {
    p <- plot_ly(
      data, 
      x = as.formula(paste0("~", y)),
      y = as.formula(paste0("~", x)),
      type = "bar",
      orientation = "h",
      marker = list(
        color = colors,
        line = list(color = "rgba(255, 255, 255, 0.1)", width = 1)
      )
    )
  } else {
    p <- plot_ly(
      data,
      x = as.formula(paste0("~", x)),
      y = as.formula(paste0("~", y)),
      type = "bar",
      marker = list(
        color = quantum_colors$primary,
        line = list(color = "rgba(255, 255, 255, 0.1)", width = 1)
      )
    )
  }
  
  apply_quantum_theme(p, title)
}

#' Create a styled donut/pie chart with Plotly
#' @param data data.frame or data.table
#' @param values character, values column name
#' @param labels character, labels column name
#' @param title character, chart title
#' @param hole numeric, size of center hole (0-1)
#' @return plotly object
quantum_donut_chart <- function(data, values, labels, title = NULL, hole = 0.6) {
  
  colors <- quantum_palette(nrow(data))
  
  plot_ly(
    data,
    values = as.formula(paste0("~", values)),
    labels = as.formula(paste0("~", labels)),
    type = "pie",
    hole = hole,
    marker = list(
      colors = colors,
      line = list(color = "#0a0a0f", width = 2)
    ),
    textfont = list(color = "white", family = "Space Grotesk"),
    textposition = "inside",
    textinfo = "percent",
    hovertemplate = "<b>%{label}</b><br>%{value:,.0f}<br>%{percent}<extra></extra>"
  ) %>%
    layout(
      title = list(
        text = title,
        font = list(
          family = "Orbitron, sans-serif",
          size = 16,
          color = "#e8e8e8"
        )
      ),
      paper_bgcolor = "transparent",
      showlegend = TRUE,
      legend = list(
        font = list(color = "rgba(255, 255, 255, 0.7)", family = "Space Grotesk"),
        bgcolor = "transparent"
      )
    ) %>%
    config(displayModeBar = FALSE)
}

#' Create a styled area chart with Plotly
#' @param data data.frame or data.table
#' @param x character, x-axis column name
#' @param y character, y-axis column names
#' @param title character, chart title
#' @param stacked logical, stack areas
#' @return plotly object
quantum_area_chart <- function(data, x, y, title = NULL, stacked = FALSE) {
  
  colors <- quantum_palette(length(y))
  
  p <- plot_ly(data, x = as.formula(paste0("~", x)))
  
  stackgroup <- if (stacked) "one" else NULL
  
  for (i in seq_along(y)) {
    p <- p %>% add_trace(
      y = as.formula(paste0("~", y[i])),
      name = y[i],
      type = "scatter",
      mode = "lines",
      line = list(color = colors[i], width = 2),
      fill = "tonexty",
      fillcolor = paste0(colors[i], "40"),
      stackgroup = stackgroup
    )
  }
  
  apply_quantum_theme(p, title)
}

#' Create a styled heatmap with Plotly
#' @param data matrix or data.frame
#' @param title character, chart title
#' @return plotly object
quantum_heatmap <- function(data, title = NULL) {
  
  plot_ly(
    z = as.matrix(data),
    type = "heatmap",
    colorscale = list(
      c(0, "#1a1a2e"),
      c(0.5, "#6366f1"),
      c(1, "#a5b4fc")
    ),
    hovertemplate = "x: %{x}<br>y: %{y}<br>value: %{z:,.2f}<extra></extra>"
  ) %>%
    apply_quantum_theme(title)
}

#' Create sparkline for inline display
#' @param values numeric vector
#' @param color character, line color
#' @param height numeric, height in pixels
#' @return plotly object
quantum_sparkline <- function(values, color = "#6366f1", height = 40) {
  
  plot_ly(
    x = seq_along(values),
    y = values,
    type = "scatter",
    mode = "lines",
    line = list(color = color, width = 2),
    fill = "tozeroy",
    fillcolor = paste0(color, "20"),
    hoverinfo = "y"
  ) %>%
    layout(
      paper_bgcolor = "transparent",
      plot_bgcolor = "transparent",
      xaxis = list(visible = FALSE),
      yaxis = list(visible = FALSE),
      margin = list(l = 0, r = 0, t = 0, b = 0),
      height = height
    ) %>%
    config(displayModeBar = FALSE)
}

