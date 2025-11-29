# ============================================================================
# QUANTUM ANALYTICS - Forecasting Module
# Clean, accessible forecasting interface
# ============================================================================

library(shiny)
library(bslib)
library(plotly)
library(data.table)

# Null coalescing operator
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# ============================================================================
# UI Module
# ============================================================================

forecasting_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    tags$style(HTML("
      .config-card { background: rgba(20,20,35,0.5); border: 1px solid rgba(255,255,255,0.1); }
      .config-card .form-control, .config-card .form-select { 
        background: rgba(0,0,0,0.3); border-color: rgba(255,255,255,0.1); color: #fff; 
      }
      .forecast-stat { 
        background: rgba(99,102,241,0.1); 
        border: 1px solid rgba(99,102,241,0.3); 
        border-radius: 8px; 
        padding: 1rem; 
      }
    ")),
    
    div(
      style = "padding: 1rem;",
      
      # Header
      div(
        class = "mb-3",
        h4(style = "font-family: 'Orbitron', sans-serif; color: #a5b4fc; margin: 0;", "Forecasting"),
        p(class = "text-muted mb-0", "Predict future trends and performance")
      ),
      
      # Config Panel
      card(
        class = "config-card mb-3",
        card_body(
          class = "py-3",
          layout_columns(
            col_widths = c(3, 3, 3, 3),
            gap = "1rem",
            
            selectInput(ns("metric"), "Metric",
              choices = list(
                "Revenue" = "revenue", 
                "Profit" = "profit", 
                "Transactions" = "transactions"
              ),
              selected = "revenue",
              width = "100%"),
            
            selectInput(ns("horizon"), "Forecast Period",
              choices = list(
                "30 Days" = "30", 
                "60 Days" = "60", 
                "90 Days" = "90"
              ),
              selected = "30",
              width = "100%"),
            
            selectInput(ns("method"), "Method",
              choices = list(
                "Exponential Smoothing" = "ets", 
                "Moving Average" = "ma", 
                "Linear Trend" = "linear"
              ),
              selected = "ets",
              width = "100%"),
            
            div(
              style = "padding-top: 1.5rem;",
              actionButton(ns("run_forecast"), "Generate Forecast", 
                class = "btn btn-primary w-100", icon = icon("chart-line"))
            )
          )
        )
      ),
      
      # Main Forecast Chart
      card(
        class = "mb-3",
        card_header(
          class = "py-2 d-flex justify-content-between align-items-center",
          span("Forecast Results"),
          span(class = "badge bg-secondary", textOutput(ns("forecast_status"), inline = TRUE))
        ),
        card_body(
          plotlyOutput(ns("forecast_chart"), height = "350px")
        )
      ),
      
      # Stats Row
      layout_columns(
        col_widths = c(3, 3, 3, 3),
        gap = "1rem",
        class = "mb-3",
        
        div(class = "forecast-stat",
          div(class = "text-muted small", "PROJECTED TOTAL"),
          div(style = "font-size: 1.25rem; color: #fff;", textOutput(ns("stat_total"), inline = TRUE))
        ),
        
        div(class = "forecast-stat",
          div(class = "text-muted small", "DAILY AVERAGE"),
          div(style = "font-size: 1.25rem; color: #fff;", textOutput(ns("stat_avg"), inline = TRUE))
        ),
        
        div(class = "forecast-stat",
          div(class = "text-muted small", "GROWTH VS CURRENT"),
          div(style = "font-size: 1.25rem;", uiOutput(ns("stat_growth")))
        ),
        
        div(class = "forecast-stat",
          div(class = "text-muted small", "CONFIDENCE"),
          div(style = "font-size: 1.25rem; color: #fff;", textOutput(ns("stat_confidence"), inline = TRUE))
        )
      ),
      
      # Bottom Row
      layout_columns(
        col_widths = c(6, 6),
        gap = "1rem",
        
        card(
          card_header(class = "py-2", "Seasonal Pattern"),
          card_body(
            plotlyOutput(ns("seasonal_chart"), height = "250px")
          )
        ),
        
        card(
          card_header(
            class = "py-2 d-flex justify-content-between align-items-center",
            "Forecast Data",
            downloadButton(ns("download_forecast"), "Export", class = "btn btn-sm btn-outline-secondary")
          ),
          card_body(
            style = "max-height: 250px; overflow-y: auto;",
            tableOutput(ns("forecast_table"))
          )
        )
      )
    )
  )
}

# ============================================================================
# Server Module
# ============================================================================

forecasting_server <- function(id, app_data) {
  moduleServer(id, function(input, output, session) {
    
    # Store forecast results
    forecast_data <- reactiveVal(NULL)
    
    # Auto-generate forecast when data is available
    observe({
      req(app_data())
      
      # Only auto-generate once
      if (is.null(forecast_data())) {
        generate_forecast_data()
      }
    })
    
    # Function to generate forecast
    generate_forecast_data <- function() {
      req(app_data())
      
      daily <- app_data()$daily_metrics
      horizon <- as.integer(input$horizon %||% 30)
      method <- input$method %||% "ets"
      metric <- input$metric %||% "revenue"
      
      # Get metric column
      metric_col <- switch(metric,
        "revenue" = "total_revenue",
        "profit" = "total_profit",
        "transactions" = "transactions",
        "total_revenue"
      )
      
      values <- daily[[metric_col]]
      values <- values[!is.na(values)]
      n <- length(values)
      
      if (n < 10) return(NULL)
      
      # Generate forecast
      if (method == "ma") {
        window <- min(30, floor(n / 3))
        base <- mean(tail(values, window))
        forecast_vals <- rep(base, horizon)
      } else if (method == "ets") {
        alpha <- 0.3
        level <- values[1]
        for (v in values[-1]) {
          level <- alpha * v + (1 - alpha) * level
        }
        trend <- (mean(tail(values, 7)) - mean(head(tail(values, 14), 7))) / 7
        forecast_vals <- level + trend * (1:horizon)
      } else {
        x <- 1:n
        fit <- lm(values ~ x)
        future_x <- (n + 1):(n + horizon)
        forecast_vals <- predict(fit, newdata = data.frame(x = future_x))
      }
      
      forecast_vals <- pmax(forecast_vals, 0)
      
      # Create dates
      last_date <- max(daily$date)
      future_dates <- seq(last_date + 1, by = "day", length.out = horizon)
      
      # Confidence intervals
      sd_val <- sd(values)
      lower <- forecast_vals - 1.96 * sd_val * sqrt((1:horizon) / horizon)
      upper <- forecast_vals + 1.96 * sd_val * sqrt((1:horizon) / horizon)
      lower <- pmax(lower, 0)
      
      forecast_data(list(
        historical = data.table(date = daily$date, value = daily[[metric_col]]),
        forecast = data.table(date = future_dates, value = forecast_vals, lower = lower, upper = upper),
        metric = metric,
        current_avg = mean(tail(values, 30))
      ))
    }
    
    # Generate forecast when button clicked
    observeEvent(input$run_forecast, {
      req(app_data())
      
      withProgress(message = "Generating forecast...", {
        generate_forecast_data()
      })
      
      showNotification("Forecast updated!", type = "message", duration = 3)
    })
    
    # Re-generate when inputs change
    observeEvent(list(input$metric, input$horizon, input$method), {
      req(app_data())
      if (!is.null(input$metric) && !is.null(input$horizon) && !is.null(input$method)) {
        generate_forecast_data()
      }
    }, ignoreInit = TRUE)
    
    # Status
    output$forecast_status <- renderText({
      if (is.null(forecast_data())) "Awaiting forecast" else "Complete"
    })
    
    # Forecast Chart
    output$forecast_chart <- renderPlotly({
      req(app_data())
      
      daily <- app_data()$daily_metrics
      fc <- forecast_data()
      
      if (is.null(fc)) {
        # Show historical only with loading message
        plot_ly(daily, x = ~date, y = ~total_revenue, type = "scatter", mode = "lines",
          line = list(color = "#6366f1", width = 2),
          name = "Historical",
          hovertemplate = "<b>%{x}</b><br>$%{y:,.0f}<extra></extra>") %>%
          layout(
            paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
            font = list(color = "rgba(255,255,255,0.7)"),
            xaxis = list(title = "", gridcolor = "rgba(255,255,255,0.05)", tickfont = list(color = "rgba(255,255,255,0.6)")),
            yaxis = list(title = "", gridcolor = "rgba(255,255,255,0.05)", tickformat = "$,.0s", tickfont = list(color = "rgba(255,255,255,0.6)")),
            margin = list(l = 60, r = 20, t = 20, b = 40),
            hoverlabel = list(bgcolor = "rgba(20,20,35,0.95)", bordercolor = "#6366f1", font = list(color = "#fff")),
            annotations = list(
              list(x = 0.5, y = 0.5, xref = "paper", yref = "paper",
                text = "Loading forecast...",
                showarrow = FALSE, font = list(color = "rgba(255,255,255,0.4)", size = 14))
            )
          ) %>%
          config(displayModeBar = FALSE)
      } else {
        hist_data <- tail(fc$historical[!is.na(value)], 90)
        
        plot_ly() %>%
          add_trace(data = hist_data, x = ~date, y = ~value,
            type = "scatter", mode = "lines",
            line = list(color = "#6366f1", width = 2),
            name = "Historical",
            hovertemplate = "<b>%{x}</b><br>Actual: $%{y:,.0f}<extra></extra>") %>%
          add_ribbons(data = fc$forecast, x = ~date,
            ymin = ~lower, ymax = ~upper,
            fillcolor = "rgba(16,185,129,0.2)",
            line = list(color = "transparent"),
            name = "95% Confidence", showlegend = TRUE,
            hoverinfo = "skip") %>%
          add_trace(data = fc$forecast, x = ~date, y = ~value,
            type = "scatter", mode = "lines",
            line = list(color = "#10b981", width = 2, dash = "dash"),
            name = "Forecast",
            hovertemplate = "<b>%{x}</b><br>Forecast: $%{y:,.0f}<extra></extra>") %>%
          layout(
            paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
            font = list(color = "rgba(255,255,255,0.7)"),
            xaxis = list(title = "", gridcolor = "rgba(255,255,255,0.05)", tickfont = list(color = "rgba(255,255,255,0.6)")),
            yaxis = list(title = "", gridcolor = "rgba(255,255,255,0.05)", tickformat = "$,.0s", tickfont = list(color = "rgba(255,255,255,0.6)")),
            legend = list(orientation = "h", y = 1.12, x = 0.5, xanchor = "center", font = list(color = "rgba(255,255,255,0.7)"), bgcolor = "rgba(0,0,0,0)"),
            margin = list(l = 60, r = 20, t = 35, b = 40),
            hovermode = "x unified",
            hoverlabel = list(bgcolor = "rgba(20,20,35,0.95)", bordercolor = "#6366f1", font = list(color = "#fff"))
          ) %>%
          config(displayModeBar = FALSE)
      }
    })
    
    # Stats
    output$stat_total <- renderText({
      if (is.null(forecast_data())) return("-")
      paste0("$", format_number(sum(forecast_data()$forecast$value)))
    })
    
    output$stat_avg <- renderText({
      if (is.null(forecast_data())) return("-")
      paste0("$", format_number(mean(forecast_data()$forecast$value)))
    })
    
    output$stat_growth <- renderUI({
      if (is.null(forecast_data())) return(span("-", style = "color: #fff;"))
      
      fc <- forecast_data()
      growth <- (mean(fc$forecast$value) / fc$current_avg - 1) * 100
      color <- if(growth >= 0) "#10b981" else "#ef4444"
      icon_name <- if(growth >= 0) "arrow-up" else "arrow-down"
      
      div(style = paste0("color: ", color, ";"),
        bsicons::bs_icon(icon_name),
        paste0(ifelse(growth >= 0, "+", ""), round(growth, 1), "%")
      )
    })
    
    output$stat_confidence <- renderText({
      if (is.null(forecast_data())) return("-")
      "95%"
    })
    
    # Seasonal Chart
    output$seasonal_chart <- renderPlotly({
      req(app_data())
      
      daily <- copy(app_data()$daily_metrics)
      daily[, dow := wday(date, label = TRUE)]
      dow_avg <- daily[, .(avg = mean(total_revenue, na.rm = TRUE)), by = dow]
      
      colors <- c("#6366f1", "#818cf8", "#06b6d4", "#10b981", "#f59e0b", "#ef4444", "#ec4899")
      
      plot_ly(dow_avg, x = ~dow, y = ~avg, type = "bar",
        marker = list(color = colors),
        hovertemplate = "<b>%{x}</b><br>Avg: $%{y:,.0f}<extra></extra>") %>%
        layout(
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
          font = list(color = "rgba(255,255,255,0.7)"),
          xaxis = list(title = "", tickfont = list(color = "rgba(255,255,255,0.6)")),
          yaxis = list(title = "", gridcolor = "rgba(255,255,255,0.05)", tickformat = "$,.0s", tickfont = list(color = "rgba(255,255,255,0.6)")),
          margin = list(l = 60, r = 20, t = 10, b = 40),
          hoverlabel = list(bgcolor = "rgba(20,20,35,0.95)", bordercolor = "#6366f1", font = list(color = "#fff"))
        ) %>%
        config(displayModeBar = FALSE)
    })
    
    # Forecast Table
    output$forecast_table <- renderTable({
      if (is.null(forecast_data())) {
        data.frame(Message = "Generate a forecast to see data")
      } else {
        fc <- forecast_data()$forecast
        data.frame(
          Date = format(fc$date, "%Y-%m-%d"),
          Forecast = paste0("$", format(round(fc$value), big.mark = ",")),
          Lower = paste0("$", format(round(fc$lower), big.mark = ",")),
          Upper = paste0("$", format(round(fc$upper), big.mark = ","))
        )
      }
    }, striped = TRUE, hover = TRUE, width = "100%")
    
    # Download
    output$download_forecast <- downloadHandler(
      filename = function() paste0("forecast_", Sys.Date(), ".csv"),
      content = function(file) {
        if (!is.null(forecast_data())) {
          fwrite(forecast_data()$forecast, file)
        }
      }
    )
    
  })
}
