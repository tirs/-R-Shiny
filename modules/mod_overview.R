# ============================================================================
# QUANTUM ANALYTICS - Overview Dashboard Module
# Clean, accessible dashboard with KPIs and visualizations
# ============================================================================

library(shiny)
library(bslib)
library(plotly)
library(data.table)

# ============================================================================
# UI Module
# ============================================================================

overview_ui <- function(id) {
ns <- NS(id)
  
  tagList(
    # Custom CSS for this page
    tags$style(HTML("
      .kpi-container { margin-bottom: 1.5rem; }
      .chart-card { margin-bottom: 1rem; }
      .chart-card .card-body { padding: 0.75rem; }
      .product-item { 
        padding: 0.75rem; 
        border-bottom: 1px solid rgba(255,255,255,0.05); 
      }
      .product-item:last-child { border-bottom: none; }
    ")),
    
    div(
      style = "padding: 1rem;",
      
      # Page Header
      div(
        class = "mb-4",
        h4(
          style = "font-family: 'Orbitron', sans-serif; color: #a5b4fc; margin: 0;",
          "Dashboard Overview"
        ),
        p(class = "text-muted mb-0", "Key performance metrics and trends")
      ),
      
      # KPI Row
      div(
        class = "kpi-container",
        layout_columns(
          col_widths = c(3, 3, 3, 3),
          gap = "1rem",
          
          card(
            class = "bg-transparent border",
            style = "border-color: #6366f1 !important; border-left: 4px solid #6366f1 !important;",
            card_body(
              class = "py-3",
              div(class = "text-muted small", "TOTAL REVENUE"),
              div(
                style = "font-size: 1.75rem; font-weight: 700; color: #fff;",
                textOutput(ns("kpi_revenue"), inline = TRUE)
              ),
              uiOutput(ns("revenue_trend"))
            )
          ),
          
          card(
            class = "bg-transparent border",
            style = "border-color: #10b981 !important; border-left: 4px solid #10b981 !important;",
            card_body(
              class = "py-3",
              div(class = "text-muted small", "NET PROFIT"),
              div(
                style = "font-size: 1.75rem; font-weight: 700; color: #fff;",
                textOutput(ns("kpi_profit"), inline = TRUE)
              ),
              uiOutput(ns("profit_trend"))
            )
          ),
          
          card(
            class = "bg-transparent border",
            style = "border-color: #06b6d4 !important; border-left: 4px solid #06b6d4 !important;",
            card_body(
              class = "py-3",
              div(class = "text-muted small", "TRANSACTIONS"),
              div(
                style = "font-size: 1.75rem; font-weight: 700; color: #fff;",
                textOutput(ns("kpi_transactions"), inline = TRUE)
              ),
              div(class = "text-muted small", "YTD Total")
            )
          ),
          
          card(
            class = "bg-transparent border",
            style = "border-color: #f59e0b !important; border-left: 4px solid #f59e0b !important;",
            card_body(
              class = "py-3",
              div(class = "text-muted small", "AVG ORDER VALUE"),
              div(
                style = "font-size: 1.75rem; font-weight: 700; color: #fff;",
                textOutput(ns("kpi_aov"), inline = TRUE)
              ),
              div(class = "text-muted small", textOutput(ns("margin_info"), inline = TRUE))
            )
          )
        )
      ),
      
      # Charts Row 1
      layout_columns(
        col_widths = c(8, 4),
        gap = "1rem",
        
        card(
          class = "chart-card",
          card_header(
            class = "d-flex justify-content-between align-items-center py-2",
            span("Revenue Trend"),
            div(
              class = "btn-group btn-group-sm",
              actionButton(ns("period_7d"), "7D", class = "btn btn-outline-secondary btn-sm"),
              actionButton(ns("period_30d"), "30D", class = "btn btn-outline-primary btn-sm"),
              actionButton(ns("period_90d"), "90D", class = "btn btn-outline-secondary btn-sm")
            )
          ),
          card_body(
            plotlyOutput(ns("revenue_trend_chart"), height = "280px")
          )
        ),
        
        card(
          class = "chart-card",
          card_header(class = "py-2", "Revenue by Category"),
          card_body(
            plotlyOutput(ns("category_donut"), height = "280px")
          )
        )
      ),
      
      # Charts Row 2
      layout_columns(
        col_widths = c(6, 6),
        gap = "1rem",
        
        card(
          class = "chart-card",
          card_header(class = "py-2", "Regional Performance"),
          card_body(
            plotlyOutput(ns("regional_chart"), height = "250px")
          )
        ),
        
        card(
          class = "chart-card",
          card_header(class = "py-2", "Monthly Revenue & Profit"),
          card_body(
            plotlyOutput(ns("monthly_comparison"), height = "250px")
          )
        )
      ),
      
      # Charts Row 3
      layout_columns(
        col_widths = c(8, 4),
        gap = "1rem",
        
        card(
          class = "chart-card",
          card_header(class = "py-2", "Sales by Channel"),
          card_body(
            plotlyOutput(ns("channel_performance"), height = "250px")
          )
        ),
        
        card(
          class = "chart-card",
          card_header(class = "py-2", "Top 5 Products"),
          card_body(
            style = "max-height: 250px; overflow-y: auto;",
            uiOutput(ns("top_products_list"))
          )
        )
      )
    )
  )
}

# ============================================================================
# Server Module
# ============================================================================

overview_server <- function(id, app_data) {
  moduleServer(id, function(input, output, session) {
    
    # Period selection
    selected_period <- reactiveVal(30)
    
    observeEvent(input$period_7d, { selected_period(7) })
    observeEvent(input$period_30d, { selected_period(30) })
    observeEvent(input$period_90d, { selected_period(90) })
    
    # KPI Outputs
    output$kpi_revenue <- renderText({
      req(app_data())
      paste0("$", format_number(app_data()$kpi$total_revenue))
    })
    
    output$kpi_profit <- renderText({
      req(app_data())
      paste0("$", format_number(app_data()$kpi$total_profit))
    })
    
    output$kpi_transactions <- renderText({
      req(app_data())
      format(app_data()$kpi$total_transactions, big.mark = ",")
    })
    
    output$kpi_aov <- renderText({
      req(app_data())
      paste0("$", format(round(app_data()$kpi$avg_order_value), big.mark = ","))
    })
    
    output$revenue_trend <- renderUI({
      req(app_data())
      growth <- app_data()$kpi$ytd_growth
      color <- if(growth >= 0) "#10b981" else "#ef4444"
      icon_name <- if(growth >= 0) "arrow-up" else "arrow-down"
      
      div(
        style = paste0("color: ", color, "; font-size: 0.85rem;"),
        bsicons::bs_icon(icon_name),
        paste0(ifelse(growth >= 0, "+", ""), round(growth, 1), "% YoY")
      )
    })
    
    output$profit_trend <- renderUI({
      req(app_data())
      sales <- app_data()$sales
      current_year <- max(sales$year)
      current <- sales[year == current_year, sum(profit)]
      previous <- sales[year == current_year - 1, sum(profit)]
      growth <- (current / previous - 1) * 100
      
      color <- if(growth >= 0) "#10b981" else "#ef4444"
      icon_name <- if(growth >= 0) "arrow-up" else "arrow-down"
      
      div(
        style = paste0("color: ", color, "; font-size: 0.85rem;"),
        bsicons::bs_icon(icon_name),
        paste0(ifelse(growth >= 0, "+", ""), round(growth, 1), "% YoY")
      )
    })
    
    output$margin_info <- renderText({
      req(app_data())
      paste0("Margin: ", round(app_data()$kpi$avg_margin, 1), "%")
    })
    
    # Revenue Trend Chart
    output$revenue_trend_chart <- renderPlotly({
      req(app_data())
      
      days <- selected_period()
      daily <- app_data()$daily_metrics
      end_date <- max(daily$date)
      start_date <- end_date - days
      
      plot_data <- daily[date >= start_date]
      
      plot_ly(plot_data, x = ~date) %>%
        add_trace(
          y = ~total_revenue,
          name = "Revenue",
          type = "scatter",
          mode = "lines",
          line = list(color = "#6366f1", width = 2),
          fill = "tozeroy",
          fillcolor = "rgba(99,102,241,0.15)"
        ) %>%
        add_trace(
          y = ~revenue_7d_avg,
          name = "7D Avg",
          type = "scatter",
          mode = "lines",
          line = list(color = "#06b6d4", width = 2, dash = "dot")
        ) %>%
        layout(
          paper_bgcolor = "rgba(0,0,0,0)",
          plot_bgcolor = "rgba(0,0,0,0)",
          font = list(color = "#a5b4fc", family = "Space Grotesk"),
          xaxis = list(
            gridcolor = "rgba(255,255,255,0.05)", 
            title = "",
            tickfont = list(color = "rgba(255,255,255,0.6)")
          ),
          yaxis = list(
            gridcolor = "rgba(255,255,255,0.05)", 
            title = "",
            tickformat = "$,.0s",
            tickfont = list(color = "rgba(255,255,255,0.6)")
          ),
          legend = list(
            orientation = "h", 
            y = 1.15, 
            x = 0.5, 
            xanchor = "center",
            font = list(color = "rgba(255,255,255,0.7)")
          ),
          margin = list(l = 60, r = 20, t = 30, b = 40),
          hovermode = "x unified",
          hoverlabel = list(
            bgcolor = "rgba(20,20,35,0.95)",
            bordercolor = "#6366f1",
            font = list(color = "#fff", family = "Space Grotesk")
          )
        ) %>%
        config(
          displayModeBar = TRUE,
          modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d", "zoomIn2d", "zoomOut2d"),
          displaylogo = FALSE,
          toImageButtonOptions = list(
            format = "png",
            filename = "revenue_trend"
          )
        )
    })
    
    # Category Donut
    output$category_donut <- renderPlotly({
      req(app_data())
      
      cat_data <- app_data()$category_metrics
      colors <- c("#6366f1", "#06b6d4", "#10b981", "#f59e0b", "#ef4444")
      
      plot_ly(
        cat_data,
        labels = ~category,
        values = ~total_revenue,
        type = "pie",
        hole = 0.5,
        marker = list(colors = colors, line = list(color = "#0a0a0f", width = 2)),
        textinfo = "percent",
        textfont = list(color = "white", size = 11),
        hovertemplate = "<b>%{label}</b><br>$%{value:,.0f}<br>%{percent}<extra></extra>"
      ) %>%
        layout(
          paper_bgcolor = "rgba(0,0,0,0)",
          showlegend = TRUE,
          legend = list(
            font = list(color = "rgba(255,255,255,0.7)", size = 10),
            bgcolor = "rgba(0,0,0,0)",
            orientation = "v",
            x = 1,
            y = 0.5
          ),
          margin = list(l = 10, r = 80, t = 10, b = 10),
          hoverlabel = list(
            bgcolor = "rgba(20,20,35,0.95)",
            bordercolor = "#6366f1",
            font = list(color = "#fff")
          )
        ) %>%
        config(displayModeBar = FALSE)
    })
    
    # Regional Chart
    output$regional_chart <- renderPlotly({
      req(app_data())
      
      regional <- app_data()$regional_metrics
      colors <- c("#6366f1", "#818cf8", "#a5b4fc", "#c7d2fe", "#e0e7ff")
      
      plot_ly(
        regional,
        y = ~reorder(region, total_revenue),
        x = ~total_revenue,
        type = "bar",
        orientation = "h",
        marker = list(color = colors[1:nrow(regional)], line = list(width = 0)),
        hovertemplate = "<b>%{y}</b><br>$%{x:,.0f}<extra></extra>"
      ) %>%
        layout(
          paper_bgcolor = "rgba(0,0,0,0)",
          plot_bgcolor = "rgba(0,0,0,0)",
          font = list(color = "rgba(255,255,255,0.7)"),
          xaxis = list(
            gridcolor = "rgba(255,255,255,0.05)",
            title = "",
            tickformat = "$,.0s",
            tickfont = list(color = "rgba(255,255,255,0.6)")
          ),
          yaxis = list(
            title = "", 
            tickfont = list(size = 11, color = "rgba(255,255,255,0.8)")
          ),
          margin = list(l = 100, r = 20, t = 10, b = 40),
          hoverlabel = list(
            bgcolor = "rgba(20,20,35,0.95)",
            bordercolor = "#6366f1",
            font = list(color = "#fff")
          )
        ) %>%
        config(displayModeBar = FALSE)
    })
    
    # Monthly Comparison
    output$monthly_comparison <- renderPlotly({
      req(app_data())
      
      monthly <- tail(app_data()$monthly_metrics[!is.na(total_revenue)], 6)
      monthly[, month_label := format(date, "%b")]
      
      plot_ly(monthly, x = ~month_label) %>%
        add_bars(y = ~total_revenue, name = "Revenue", 
                 marker = list(color = "#6366f1"),
                 hovertemplate = "<b>%{x}</b><br>Revenue: $%{y:,.0f}<extra></extra>") %>%
        add_bars(y = ~total_profit, name = "Profit", 
                 marker = list(color = "#10b981"),
                 hovertemplate = "<b>%{x}</b><br>Profit: $%{y:,.0f}<extra></extra>") %>%
        layout(
          barmode = "group",
          paper_bgcolor = "rgba(0,0,0,0)",
          plot_bgcolor = "rgba(0,0,0,0)",
          font = list(color = "rgba(255,255,255,0.7)"),
          xaxis = list(title = "", tickfont = list(color = "rgba(255,255,255,0.6)")),
          yaxis = list(
            gridcolor = "rgba(255,255,255,0.05)", 
            title = "", 
            tickformat = "$,.0s",
            tickfont = list(color = "rgba(255,255,255,0.6)")
          ),
          legend = list(
            orientation = "h", 
            y = 1.15, 
            x = 0.5, 
            xanchor = "center",
            font = list(color = "rgba(255,255,255,0.7)"),
            bgcolor = "rgba(0,0,0,0)"
          ),
          margin = list(l = 60, r = 20, t = 30, b = 40),
          hoverlabel = list(
            bgcolor = "rgba(20,20,35,0.95)",
            bordercolor = "#6366f1",
            font = list(color = "#fff")
          )
        ) %>%
        config(displayModeBar = FALSE)
    })
    
    # Channel Performance
    output$channel_performance <- renderPlotly({
      req(app_data())
      
      sales <- app_data()$sales
      channel_data <- sales[, .(revenue = sum(revenue)), by = channel]
      setorder(channel_data, -revenue)
      
      plot_ly(
        channel_data,
        x = ~channel,
        y = ~revenue,
        type = "bar",
        marker = list(
          color = c("#6366f1", "#818cf8", "#06b6d4", "#10b981", "#f59e0b")
        ),
        hovertemplate = "<b>%{x}</b><br>$%{y:,.0f}<extra></extra>"
      ) %>%
        layout(
          paper_bgcolor = "rgba(0,0,0,0)",
          plot_bgcolor = "rgba(0,0,0,0)",
          font = list(color = "rgba(255,255,255,0.7)"),
          xaxis = list(title = "", tickfont = list(color = "rgba(255,255,255,0.6)")),
          yaxis = list(
            gridcolor = "rgba(255,255,255,0.05)", 
            title = "", 
            tickformat = "$,.0s",
            tickfont = list(color = "rgba(255,255,255,0.6)")
          ),
          margin = list(l = 60, r = 20, t = 10, b = 40),
          hoverlabel = list(
            bgcolor = "rgba(20,20,35,0.95)",
            bordercolor = "#6366f1",
            font = list(color = "#fff")
          )
        ) %>%
        config(displayModeBar = FALSE)
    })
    
    # Top Products
    output$top_products_list <- renderUI({
      req(app_data())
      
      products <- head(app_data()$products[order(-total_revenue)], 5)
      
      tagList(
        lapply(1:nrow(products), function(i) {
          prod <- products[i]
          div(
            class = "product-item d-flex justify-content-between align-items-center",
            div(
              span(
                class = "badge bg-primary me-2",
                style = "min-width: 24px;",
                i
              ),
              span(style = "color: #fff;", prod$product_name)
            ),
            div(
              class = "text-end",
              div(style = "color: #10b981; font-weight: 600;",
                  paste0("$", format_number(prod$total_revenue))),
              tags$small(class = "text-muted", paste0(format(prod$units_sold, big.mark = ","), " units"))
            )
          )
        })
      )
    })
    
  })
}
