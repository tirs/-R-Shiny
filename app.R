# ============================================================================
# QUANTUM ANALYTICS - Advanced Business Intelligence Dashboard
# A Professional R Shiny Application Showcase
# Author: Portfolio Project
# Tech Stack: R Shiny, bslib (Bootstrap 5), data.table, plotly, ggplot2, ggiraph
# ============================================================================

# Load required packages
library(shiny)
library(bslib)
library(data.table)
library(plotly)
library(ggplot2)
library(ggiraph)
library(DT)
library(shinycssloaders)
library(lubridate)
library(scales)
library(viridis)
library(htmltools)

# Source modules
source("modules/mod_overview.R")
source("modules/mod_analytics.R")
source("modules/mod_forecasting.R")
source("modules/mod_reports.R")
source("utils/data_processing.R")
source("utils/plot_themes.R")

# ============================================================================
# CUSTOM THEME - Glass Morphism Dark Theme with Bootstrap 5
# ============================================================================

quantum_theme <- bs_theme(

  version = 5,

  bootswatch = NULL,
  bg = "#0a0a0f",
  fg = "#e8e8e8",
  primary = "#6366f1",
  secondary = "#818cf8",
  success = "#10b981",
  info = "#06b6d4",
  warning = "#f59e0b",
  danger = "#ef4444",
  base_font = font_google("Space Grotesk"),
  heading_font = font_google("Orbitron"),
  code_font = font_google("JetBrains Mono"),
  font_scale = 1.0,
  `enable-rounded` = TRUE,
  `enable-shadows` = TRUE
) |>
  bs_add_rules(sass::sass_file("www/custom.scss"))

# ============================================================================
# UI - User Interface
# ============================================================================

ui <- page_navbar(
  title = tags$div(
    class = "brand-container",
    tags$span(class = "brand-icon", HTML("&#9670;")),
    tags$span(class = "brand-text", "QUANTUM"),
    tags$span(class = "brand-subtext", "ANALYTICS")
  ),
  id = "main_navbar",
  theme = quantum_theme,
  fillable = TRUE,
  header = tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "styles.css"),
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(rel = "preconnect", href = "https://fonts.gstatic.com", crossorigin = NA),
    tags$link(
      href = "https://fonts.googleapis.com/css2?family=Orbitron:wght@400;500;600;700&family=Space+Grotesk:wght@300;400;500;600;700&family=JetBrains+Mono:wght@400;500&display=swap",
      rel = "stylesheet"
    ),
    tags$script(src = "app.js")
  ),
  
  # Navigation Panel 1: Overview Dashboard
  nav_panel(
    title = "Overview",
    icon = icon("chart-line"),
    overview_ui("overview")
  ),
  
  # Navigation Panel 2: Deep Analytics
  nav_panel(
    title = "Analytics",
    icon = icon("magnifying-glass-chart"),
    analytics_ui("analytics")
  ),
  
  # Navigation Panel 3: Forecasting
  nav_panel(
    title = "Forecasting",
    icon = icon("wand-magic-sparkles"),
    forecasting_ui("forecasting")
  ),
  
  # Navigation Panel 4: Reports
  nav_panel(
    title = "Reports",
    icon = icon("file-pdf"),
    reports_ui("reports")
  ),
  
  # Navbar spacer and controls
  nav_spacer(),
  
  nav_item(
    tags$div(
      class = "nav-datetime",
      textOutput("current_time", inline = TRUE)
    )
  ),
  
  nav_item(
    actionButton(
      "settings_btn",
      label = NULL,
      icon = icon("gear"),
      class = "btn btn-link nav-link",
      style = "color: rgba(255,255,255,0.7);"
    )
  )
)

# ============================================================================
# SERVER - Server Logic
# ============================================================================

server <- function(input, output, session) {
  
  # Reactive values for global state
  app_state <- reactiveValues(
    theme_dark = TRUE,
    data_loaded = FALSE,
    last_refresh = Sys.time()
  )
  
  # Load and process data
  app_data <- reactive({
    app_state$last_refresh  # Dependency for refresh
    generate_demo_data()
  }) |> bindCache(app_state$last_refresh)
  
  # Current time display
  output$current_time <- renderText({
    invalidateLater(1000, session)
    format(Sys.time(), "%b %d, %Y | %H:%M:%S")
  })
  
  # Settings Modal
  observeEvent(input$settings_btn, {
    showModal(modalDialog(
      title = tags$div(
        style = "display: flex; align-items: center; gap: 0.5rem;",
        icon("gear", style = "color: #6366f1;"),
        span("Settings", style = "font-family: 'Orbitron', sans-serif; color: #a5b4fc;")
      ),
      easyClose = TRUE,
      size = "m",
      footer = modalButton("Close"),
      
      tags$div(
        style = "padding: 1rem 0;",
        
        # Data Management Section
        tags$h6(style = "color: #a5b4fc; margin-bottom: 1rem;", "Data Management"),
        
        tags$div(
          class = "d-flex justify-content-between align-items-center p-3 mb-2",
          style = "background: rgba(99,102,241,0.1); border-radius: 8px;",
          tags$div(
            tags$div(style = "color: #fff; font-weight: 500;", "Refresh Data"),
            tags$small(class = "text-muted", "Reload all dashboard data")
          ),
          actionButton("modal_refresh", "Refresh", class = "btn btn-primary btn-sm", icon = icon("rotate"))
        ),
        
        tags$hr(style = "border-color: rgba(255,255,255,0.1);"),
        
        # About Section
        tags$h6(style = "color: #a5b4fc; margin-bottom: 1rem;", "About"),
        
        tags$div(
          class = "p-3",
          style = "background: rgba(255,255,255,0.02); border-radius: 8px;",
          tags$div(style = "color: #fff; font-weight: 600; margin-bottom: 0.5rem;", "Quantum Analytics"),
          tags$div(style = "color: rgba(255,255,255,0.6); font-size: 0.85rem;", "Version 1.0.0"),
          tags$div(style = "color: rgba(255,255,255,0.6); font-size: 0.85rem; margin-top: 0.5rem;", 
                   "Advanced Business Intelligence Dashboard built with R Shiny, featuring real-time analytics, forecasting, and reporting capabilities."),
          tags$div(
            style = "margin-top: 1rem;",
            tags$span(class = "badge bg-primary me-1", "R Shiny"),
            tags$span(class = "badge bg-secondary me-1", "Bootstrap 5"),
            tags$span(class = "badge bg-info me-1", "Plotly"),
            tags$span(class = "badge bg-success", "data.table")
          )
        )
      )
    ))
  })
  
  # Modal refresh button handler
  observeEvent(input$modal_refresh, {
    app_state$last_refresh <- Sys.time()
    removeModal()
    showNotification(
      "Data refreshed successfully",
      type = "message",
      duration = 3
    )
  })
  
  # Data refresh handler (for any other refresh triggers)
  observeEvent(input$refresh_data, {
    app_state$last_refresh <- Sys.time()
    showNotification(
      "Data refreshed successfully",
      type = "message",
      duration = 3
    )
  })
  
  # Module servers
  overview_server("overview", app_data)
  analytics_server("analytics", app_data)
  forecasting_server("forecasting", app_data)
  reports_server("reports", app_data)
  
}

# ============================================================================
# RUN APPLICATION
# ============================================================================

shinyApp(ui = ui, server = server)

