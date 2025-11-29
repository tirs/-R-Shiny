# ============================================================================
# QUANTUM ANALYTICS - Analytics Module
# Clean, accessible data exploration interface
# ============================================================================

library(shiny)
library(bslib)
library(plotly)
library(data.table)
library(DT)

# ============================================================================
# UI Module
# ============================================================================

analytics_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    tags$style(HTML("
      .filter-card { background: rgba(20,20,35,0.5); border: 1px solid rgba(255,255,255,0.1); }
      .filter-card .form-control, .filter-card .form-select { 
        background: rgba(0,0,0,0.3); 
        border-color: rgba(255,255,255,0.1); 
        color: #fff; 
      }
      .nav-pills .nav-link { color: rgba(255,255,255,0.7); }
      .nav-pills .nav-link.active { background: #6366f1; }
      .stat-box { 
        background: rgba(99,102,241,0.1); 
        border: 1px solid rgba(99,102,241,0.3); 
        border-radius: 8px; 
        padding: 1rem; 
        text-align: center; 
      }
    ")),
    
    div(
      style = "padding: 1rem;",
      
      # Page Header
      div(
        class = "mb-3",
        h4(style = "font-family: 'Orbitron', sans-serif; color: #a5b4fc; margin: 0;", "Analytics"),
        p(class = "text-muted mb-0", "Explore and analyze your data")
      ),
      
      # Filters
      card(
        class = "filter-card mb-3",
        card_body(
          class = "py-2",
          layout_columns(
            col_widths = c(2, 2, 2, 3, 3),
            gap = "1rem",
            
            selectInput(ns("filter_category"), "Category",
              choices = c("All Categories" = "all", "Electronics", "Software", "Services", "Hardware", "Consulting"), 
              width = "100%"),
            selectInput(ns("filter_region"), "Region", 
              choices = c("All Regions" = "all", "North America", "Europe", "Asia Pacific", "Latin America", "Middle East"), 
              width = "100%"),
            selectInput(ns("filter_channel"), "Channel",
              choices = c("All Channels" = "all", "Direct", "Partner", "Online", "Retail", "Enterprise"), 
              width = "100%"),
            dateRangeInput(ns("filter_dates"), "Date Range",
              start = Sys.Date() - 365, end = Sys.Date(), width = "100%"),
            div(
              style = "padding-top: 1.5rem;",
              uiOutput(ns("filter_summary"))
            )
          )
        )
      ),
      
      # Tabs
      navset_pill(
        id = ns("analytics_tabs"),
        
        # Sales Tab
        nav_panel(
          title = "Sales",
          div(
            class = "mt-3",
            layout_columns(
              col_widths = c(6, 6),
              gap = "1rem",
              
              card(
                card_header(class = "py-2", "Revenue Over Time"),
                card_body(plotlyOutput(ns("sales_chart"), height = "300px"))
              ),
              
              card(
                card_header(class = "py-2", "Order Distribution"),
                card_body(plotlyOutput(ns("distribution_chart"), height = "300px"))
              )
            )
          )
        ),
        
        # Products Tab
        nav_panel(
          title = "Products",
          div(
            class = "mt-3",
            layout_columns(
              col_widths = c(5, 7),
              gap = "1rem",
              
              card(
                card_header(class = "py-2", "Category Performance"),
                card_body(plotlyOutput(ns("category_chart"), height = "350px"))
              ),
              
              card(
                card_header(
                  class = "py-2 d-flex justify-content-between align-items-center",
                  "Product Table",
                  downloadButton(ns("download_products"), "Export", class = "btn btn-sm btn-outline-secondary")
                ),
                card_body(DTOutput(ns("product_table")))
              )
            )
          )
        ),
        
        # Customers Tab
        nav_panel(
          title = "Customers",
          div(
            class = "mt-3",
            
            # Customer KPIs
            layout_columns(
              col_widths = c(3, 3, 3, 3),
              gap = "1rem",
              
              div(class = "stat-box",
                div(class = "text-muted small", "TOTAL CUSTOMERS"),
                div(style = "font-size: 1.5rem; color: #fff;", textOutput(ns("total_customers"), inline = TRUE))
              ),
              div(class = "stat-box",
                div(class = "text-muted small", "AVG SATISFACTION"),
                div(style = "font-size: 1.5rem; color: #fff;", textOutput(ns("avg_satisfaction"), inline = TRUE))
              ),
              div(class = "stat-box",
                div(class = "text-muted small", "AVG NPS"),
                div(style = "font-size: 1.5rem; color: #fff;", textOutput(ns("avg_nps"), inline = TRUE))
              ),
              div(class = "stat-box",
                div(class = "text-muted small", "AVG LIFETIME VALUE"),
                div(style = "font-size: 1.5rem; color: #fff;", textOutput(ns("avg_ltv"), inline = TRUE))
              )
            ),
            
            layout_columns(
              col_widths = c(6, 6),
              gap = "1rem",
              class = "mt-3",
              
              card(
                card_header(class = "py-2", "Customer Segments"),
                card_body(plotlyOutput(ns("segment_chart"), height = "300px"))
              ),
              
              card(
                card_header(class = "py-2", "Customer Tiers"),
                card_body(plotlyOutput(ns("tier_chart"), height = "300px"))
              )
            )
          )
        ),
        
        # Trends Tab
        nav_panel(
          title = "Trends",
          div(
            class = "mt-3",
            layout_columns(
              col_widths = c(6, 6),
              gap = "1rem",
              
              card(
                card_header(class = "py-2", "Metric Correlations"),
                card_body(plotlyOutput(ns("correlation_chart"), height = "350px"))
              ),
              
              card(
                card_header(class = "py-2", "Revenue Drivers"),
                card_body(plotlyOutput(ns("drivers_chart"), height = "350px"))
              )
            )
          )
        )
      )
    )
  )
}

# ============================================================================
# Server Module
# ============================================================================

analytics_server <- function(id, app_data) {
  moduleServer(id, function(input, output, session) {
    
    # Update filters
    observe({
      req(app_data())
      meta <- app_data()$metadata
      
      updateSelectInput(session, "filter_category",
        choices = c("All" = "all", setNames(meta$categories, meta$categories)))
      updateSelectInput(session, "filter_region",
        choices = c("All" = "all", setNames(meta$regions, meta$regions)))
      updateSelectInput(session, "filter_channel",
        choices = c("All" = "all", setNames(meta$channels, meta$channels)))
      updateDateRangeInput(session, "filter_dates",
        start = meta$date_range[1], end = meta$date_range[2])
    })
    
    # Filtered data
    filtered_sales <- reactive({
      req(app_data())
      dt <- copy(app_data()$sales)
      
      if (!is.null(input$filter_category) && input$filter_category != "all") {
        dt <- dt[category == input$filter_category]
      }
      if (!is.null(input$filter_region) && input$filter_region != "all") {
        dt <- dt[region == input$filter_region]
      }
      if (!is.null(input$filter_channel) && input$filter_channel != "all") {
        dt <- dt[channel == input$filter_channel]
      }
      if (!is.null(input$filter_dates)) {
        dt <- dt[date >= input$filter_dates[1] & date <= input$filter_dates[2]]
      }
      dt
    })
    
    # Filter summary
    output$filter_summary <- renderUI({
      req(filtered_sales())
      n_records <- nrow(filtered_sales())
      total_rev <- sum(filtered_sales()$revenue)
      
      div(
        style = "background: rgba(99,102,241,0.15); border-radius: 8px; padding: 0.5rem 1rem;",
        div(style = "color: #a5b4fc; font-size: 0.75rem;", "FILTERED RESULTS"),
        div(style = "color: #fff; font-weight: 600;", 
            paste0(format(n_records, big.mark = ","), " records")),
        div(style = "color: #10b981; font-size: 0.85rem;", 
            paste0("$", format_number(total_rev), " total"))
      )
    })
    
    # Sales Chart
    output$sales_chart <- renderPlotly({
      req(filtered_sales(), nrow(filtered_sales()) > 0)
      
      daily <- filtered_sales()[, .(revenue = sum(revenue)), by = date]
      setorder(daily, date)
      
      plot_ly(daily, x = ~date, y = ~revenue, type = "scatter", mode = "lines",
        line = list(color = "#6366f1", width = 2),
        fill = "tozeroy", fillcolor = "rgba(99,102,241,0.15)",
        hovertemplate = "<b>%{x}</b><br>$%{y:,.0f}<extra></extra>") %>%
        layout(
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
          font = list(color = "rgba(255,255,255,0.7)"),
          xaxis = list(title = "", gridcolor = "rgba(255,255,255,0.05)", tickfont = list(color = "rgba(255,255,255,0.6)")),
          yaxis = list(title = "Revenue", gridcolor = "rgba(255,255,255,0.05)", tickformat = "$,.0s", tickfont = list(color = "rgba(255,255,255,0.6)")),
          margin = list(l = 60, r = 20, t = 20, b = 40),
          hoverlabel = list(bgcolor = "rgba(20,20,35,0.95)", bordercolor = "#6366f1", font = list(color = "#fff"))
        ) %>%
        config(displayModeBar = FALSE)
    })
    
    # Distribution Chart
    output$distribution_chart <- renderPlotly({
      req(filtered_sales(), nrow(filtered_sales()) > 0)
      
      plot_ly(filtered_sales(), x = ~revenue, type = "histogram",
        marker = list(color = "#6366f1", line = list(color = "#1a1a2e", width = 0.5)),
        nbinsx = 30,
        hovertemplate = "Range: $%{x}<br>Count: %{y}<extra></extra>") %>%
        layout(
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
          font = list(color = "rgba(255,255,255,0.7)"),
          xaxis = list(title = "Order Value", gridcolor = "rgba(255,255,255,0.05)", tickfont = list(color = "rgba(255,255,255,0.6)")),
          yaxis = list(title = "Count", gridcolor = "rgba(255,255,255,0.05)", tickfont = list(color = "rgba(255,255,255,0.6)")),
          margin = list(l = 60, r = 20, t = 20, b = 40),
          hoverlabel = list(bgcolor = "rgba(20,20,35,0.95)", bordercolor = "#6366f1", font = list(color = "#fff"))
        ) %>%
        config(displayModeBar = FALSE)
    })
    
    # Category Chart - uses filtered data
    output$category_chart <- renderPlotly({
      req(filtered_sales(), nrow(filtered_sales()) > 0)
      
      # Aggregate from filtered data
      cat_data <- filtered_sales()[, .(total_revenue = sum(revenue)), by = category]
      setorder(cat_data, -total_revenue)
      
      colors <- c("#6366f1", "#06b6d4", "#10b981", "#f59e0b", "#ef4444")
      
      plot_ly(cat_data, x = ~category, y = ~total_revenue, type = "bar",
        marker = list(color = colors[1:min(nrow(cat_data), 5)]),
        hovertemplate = "<b>%{x}</b><br>$%{y:,.0f}<extra></extra>") %>%
        layout(
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
          font = list(color = "rgba(255,255,255,0.7)"),
          xaxis = list(title = "", tickfont = list(color = "rgba(255,255,255,0.6)")),
          yaxis = list(title = "Revenue", gridcolor = "rgba(255,255,255,0.05)", tickformat = "$,.0s"),
          margin = list(l = 60, r = 20, t = 20, b = 60),
          hoverlabel = list(bgcolor = "rgba(20,20,35,0.95)", bordercolor = "#6366f1", font = list(color = "#fff"))
        ) %>%
        config(displayModeBar = FALSE)
    })
    
    # Product Table
    output$product_table <- renderDT({
      req(app_data())
      
      products <- app_data()$products[, .(
        Product = product_name,
        Category = category,
        Price = paste0("$", format(round(base_price), big.mark = ",")),
        Units = format(units_sold, big.mark = ","),
        Revenue = paste0("$", format(round(total_revenue), big.mark = ",")),
        Rating = rating
      )]
      
      datatable(products, 
        options = list(pageLength = 8, dom = 'tp', scrollX = TRUE),
        class = 'compact stripe', rownames = FALSE)
    })
    
    output$download_products <- downloadHandler(
      filename = function() paste0("products_", Sys.Date(), ".csv"),
      content = function(file) fwrite(app_data()$products, file)
    )
    
    # Customer Stats
    output$total_customers <- renderText({
      req(app_data())
      format(nrow(app_data()$customers), big.mark = ",")
    })
    
    output$avg_satisfaction <- renderText({
      req(app_data())
      paste0(round(mean(app_data()$customers$satisfaction_score), 1), "/5")
    })
    
    output$avg_nps <- renderText({
      req(app_data())
      round(mean(app_data()$customers$nps_score))
    })
    
    output$avg_ltv <- renderText({
      req(app_data())
      paste0("$", format_number(mean(app_data()$customers$lifetime_value)))
    })
    
    # Segment Chart
    output$segment_chart <- renderPlotly({
      req(app_data())
      
      customers <- app_data()$customers
      seg_data <- customers[, .N, by = segment]
      colors <- c("#6366f1", "#06b6d4", "#10b981", "#f59e0b", "#ef4444")
      
      plot_ly(seg_data, labels = ~segment, values = ~N, type = "pie",
        marker = list(colors = colors, line = list(color = "#0a0a0f", width = 2)),
        textinfo = "label+percent",
        textfont = list(color = "white"),
        hovertemplate = "<b>%{label}</b><br>%{value:,} customers<br>%{percent}<extra></extra>") %>%
        layout(
          paper_bgcolor = "rgba(0,0,0,0)",
          showlegend = FALSE,
          margin = list(l = 20, r = 20, t = 20, b = 20),
          hoverlabel = list(bgcolor = "rgba(20,20,35,0.95)", bordercolor = "#6366f1", font = list(color = "#fff"))
        ) %>%
        config(displayModeBar = FALSE)
    })
    
    # Tier Chart
    output$tier_chart <- renderPlotly({
      req(app_data())
      
      customers <- app_data()$customers
      tier_data <- customers[, .N, by = customer_tier]
      tier_data[, customer_tier := factor(customer_tier, levels = c("Platinum", "Gold", "Silver", "Bronze"))]
      setorder(tier_data, customer_tier)
      
      colors <- c("Platinum" = "#a5b4fc", "Gold" = "#fbbf24", "Silver" = "#9ca3af", "Bronze" = "#d97706")
      
      plot_ly(tier_data, x = ~customer_tier, y = ~N, type = "bar",
        marker = list(color = colors[as.character(tier_data$customer_tier)]),
        hovertemplate = "<b>%{x}</b><br>%{y:,} customers<extra></extra>") %>%
        layout(
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
          font = list(color = "rgba(255,255,255,0.7)"),
          xaxis = list(title = "", tickfont = list(color = "rgba(255,255,255,0.6)")),
          yaxis = list(title = "Customers", gridcolor = "rgba(255,255,255,0.05)", tickfont = list(color = "rgba(255,255,255,0.6)")),
          margin = list(l = 60, r = 20, t = 20, b = 40),
          hoverlabel = list(bgcolor = "rgba(20,20,35,0.95)", bordercolor = "#6366f1", font = list(color = "#fff"))
        ) %>%
        config(displayModeBar = FALSE)
    })
    
    # Correlation Chart - uses filtered data
    output$correlation_chart <- renderPlotly({
      req(filtered_sales(), nrow(filtered_sales()) > 0)
      
      sales <- filtered_sales()[, .(revenue, profit, cost, quantity, unit_price, margin)]
      cor_matrix <- cor(sales, use = "complete.obs")
      
      plot_ly(
        x = colnames(cor_matrix), y = rownames(cor_matrix), z = cor_matrix,
        type = "heatmap",
        colorscale = list(c(0, "#ef4444"), c(0.5, "#1a1a2e"), c(1, "#10b981")),
        zmin = -1, zmax = 1,
        hovertemplate = "%{x} vs %{y}<br>Correlation: %{z:.2f}<extra></extra>") %>%
        layout(
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
          font = list(color = "rgba(255,255,255,0.7)"),
          xaxis = list(title = "", tickangle = -45, tickfont = list(color = "rgba(255,255,255,0.6)")),
          yaxis = list(title = "", tickfont = list(color = "rgba(255,255,255,0.6)")),
          margin = list(l = 80, r = 20, t = 20, b = 80),
          hoverlabel = list(bgcolor = "rgba(20,20,35,0.95)", bordercolor = "#6366f1", font = list(color = "#fff"))
        ) %>%
        config(displayModeBar = FALSE)
    })
    
    # Revenue Drivers - uses filtered data
    output$drivers_chart <- renderPlotly({
      req(filtered_sales(), nrow(filtered_sales()) > 0)
      
      sales <- filtered_sales()
      numeric_cols <- c("quantity", "unit_price", "cost", "discount", "margin")
      
      correlations <- sapply(numeric_cols, function(col) {
        cor(sales$revenue, sales[[col]], use = "complete.obs")
      })
      
      cor_data <- data.table(
        variable = names(correlations),
        correlation = as.numeric(correlations)
      )
      cor_data[, abs_corr := abs(correlation)]
      setorder(cor_data, abs_corr)
      cor_data[, color := ifelse(correlation >= 0, "#10b981", "#ef4444")]
      
      plot_ly(cor_data, y = ~variable, x = ~correlation, type = "bar",
        orientation = "h", marker = list(color = ~color),
        hovertemplate = "<b>%{y}</b><br>Correlation: %{x:.2f}<extra></extra>") %>%
        layout(
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
          font = list(color = "rgba(255,255,255,0.7)"),
          xaxis = list(title = "Correlation", range = c(-1, 1), gridcolor = "rgba(255,255,255,0.05)", tickfont = list(color = "rgba(255,255,255,0.6)")),
          yaxis = list(title = "", tickfont = list(color = "rgba(255,255,255,0.6)")),
          margin = list(l = 80, r = 20, t = 20, b = 40),
          hoverlabel = list(bgcolor = "rgba(20,20,35,0.95)", bordercolor = "#6366f1", font = list(color = "#fff"))
        ) %>%
        config(displayModeBar = FALSE)
    })
    
  })
}
