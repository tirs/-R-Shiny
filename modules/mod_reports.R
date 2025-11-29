# ============================================================================
# QUANTUM ANALYTICS - Reports Module
# Clean, accessible report generation interface
# ============================================================================

library(shiny)
library(bslib)
library(data.table)

# ============================================================================
# UI Module
# ============================================================================

reports_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    tags$style(HTML("
      .report-card {
        background: rgba(20,20,35,0.5);
        border: 1px solid rgba(255,255,255,0.1);
        border-radius: 12px;
        padding: 1.25rem;
        cursor: pointer;
        transition: all 0.3s ease;
      }
      .report-card:hover {
        background: rgba(99,102,241,0.1);
        border-color: rgba(99,102,241,0.5);
        transform: translateY(-2px);
      }
      .report-card.selected {
        background: rgba(99,102,241,0.15);
        border-color: #6366f1;
      }
      .report-icon {
        width: 48px;
        height: 48px;
        background: rgba(99,102,241,0.2);
        border-radius: 10px;
        display: flex;
        align-items: center;
        justify-content: center;
        font-size: 1.25rem;
        color: #818cf8;
      }
      .config-section {
        background: rgba(20,20,35,0.5);
        border: 1px solid rgba(255,255,255,0.1);
        border-radius: 12px;
        padding: 1.25rem;
      }
      .config-section .form-control, .config-section .form-select {
        background: rgba(0,0,0,0.3);
        border-color: rgba(255,255,255,0.1);
        color: #fff;
      }
      .preview-section {
        background: rgba(20,20,35,0.3);
        border: 1px solid rgba(255,255,255,0.05);
        border-radius: 12px;
        padding: 1.5rem;
        min-height: 400px;
      }
      .metric-row {
        display: flex;
        justify-content: space-between;
        padding: 0.75rem 0;
        border-bottom: 1px solid rgba(255,255,255,0.05);
      }
      .metric-row:last-child { border-bottom: none; }
    ")),
    
    div(
      style = "padding: 1rem;",
      
      # Header
      div(
        class = "mb-4",
        h4(style = "font-family: 'Orbitron', sans-serif; color: #a5b4fc; margin: 0;", "Reports"),
        p(class = "text-muted mb-0", "Generate and export business reports")
      ),
      
      layout_columns(
        col_widths = c(8, 4),
        gap = "1.5rem",
        
        # Left: Report Types and Preview
        div(
          # Report Type Selection
          h6(class = "text-muted mb-3", "SELECT REPORT TYPE"),
          
          layout_columns(
            col_widths = c(4, 4, 4),
            gap = "1rem",
            class = "mb-4",
            
            div(
              class = "report-card",
              id = ns("card_executive"),
              onclick = sprintf("Shiny.setInputValue('%s', 'executive', {priority: 'event'})", ns("report_type")),
              div(class = "d-flex align-items-center gap-3",
                div(class = "report-icon", icon("chart-pie")),
                div(
                  div(style = "color: #fff; font-weight: 600;", "Executive Summary"),
                  div(class = "text-muted small", "High-level KPIs")
                )
              )
            ),
            
            div(
              class = "report-card",
              id = ns("card_sales"),
              onclick = sprintf("Shiny.setInputValue('%s', 'sales', {priority: 'event'})", ns("report_type")),
              div(class = "d-flex align-items-center gap-3",
                div(class = "report-icon", icon("dollar-sign")),
                div(
                  div(style = "color: #fff; font-weight: 600;", "Sales Report"),
                  div(class = "text-muted small", "Revenue analysis")
                )
              )
            ),
            
            div(
              class = "report-card",
              id = ns("card_products"),
              onclick = sprintf("Shiny.setInputValue('%s', 'products', {priority: 'event'})", ns("report_type")),
              div(class = "d-flex align-items-center gap-3",
                div(class = "report-icon", icon("box")),
                div(
                  div(style = "color: #fff; font-weight: 600;", "Product Report"),
                  div(class = "text-muted small", "Product performance")
                )
              )
            )
          ),
          
          layout_columns(
            col_widths = c(4, 4, 4),
            gap = "1rem",
            class = "mb-4",
            
            div(
              class = "report-card",
              id = ns("card_customers"),
              onclick = sprintf("Shiny.setInputValue('%s', 'customers', {priority: 'event'})", ns("report_type")),
              div(class = "d-flex align-items-center gap-3",
                div(class = "report-icon", icon("users")),
                div(
                  div(style = "color: #fff; font-weight: 600;", "Customer Report"),
                  div(class = "text-muted small", "Customer insights")
                )
              )
            ),
            
            div(
              class = "report-card",
              id = ns("card_regional"),
              onclick = sprintf("Shiny.setInputValue('%s', 'regional', {priority: 'event'})", ns("report_type")),
              div(class = "d-flex align-items-center gap-3",
                div(class = "report-icon", icon("globe")),
                div(
                  div(style = "color: #fff; font-weight: 600;", "Regional Report"),
                  div(class = "text-muted small", "Geographic breakdown")
                )
              )
            ),
            
            div(
              class = "report-card",
              id = ns("card_trends"),
              onclick = sprintf("Shiny.setInputValue('%s', 'trends', {priority: 'event'})", ns("report_type")),
              div(class = "d-flex align-items-center gap-3",
                div(class = "report-icon", icon("chart-line")),
                div(
                  div(style = "color: #fff; font-weight: 600;", "Trends Report"),
                  div(class = "text-muted small", "Historical trends")
                )
              )
            )
          ),
          
          # Preview Section
          h6(class = "text-muted mb-3", "REPORT PREVIEW"),
          div(
            class = "preview-section",
            uiOutput(ns("report_preview"))
          )
        ),
        
        # Right: Configuration
        div(
          class = "config-section",
          
          h6(class = "text-muted mb-3", "CONFIGURATION"),
          
          selectInput(ns("report_period"), "Report Period",
            choices = c(
              "Last 7 Days" = "7d",
              "Last 30 Days" = "30d",
              "Last Quarter" = "quarter",
              "Year to Date" = "ytd"
            ),
            selected = "30d",
            width = "100%"
          ),
          
          selectInput(ns("report_format"), "Export Format",
            choices = c(
              "PDF Document" = "pdf",
              "Excel Spreadsheet" = "xlsx",
              "CSV Data" = "csv"
            ),
            selected = "pdf",
            width = "100%"
          ),
          
          checkboxGroupInput(ns("sections"), "Include Sections",
            choices = c(
              "Summary" = "summary",
              "Charts" = "charts",
              "Tables" = "tables",
              "Insights" = "insights"
            ),
            selected = c("summary", "charts", "tables"),
            width = "100%"
          ),
          
          hr(style = "border-color: rgba(255,255,255,0.1);"),
          
          actionButton(ns("generate"), "Generate Report",
            class = "btn btn-primary w-100 mb-2",
            icon = icon("file-export")
          ),
          
          downloadButton(ns("download"), "Download Report",
            class = "btn btn-outline-secondary w-100"
          ),
          
          hr(style = "border-color: rgba(255,255,255,0.1);"),
          
          h6(class = "text-muted mb-2", "RECENT REPORTS"),
          uiOutput(ns("recent_reports"))
        )
      )
    )
  )
}

# ============================================================================
# Server Module
# ============================================================================

reports_server <- function(id, app_data) {
  moduleServer(id, function(input, output, session) {
    
    selected_type <- reactiveVal("executive")
    report_history <- reactiveVal(list())
    
    observeEvent(input$report_type, {
      selected_type(input$report_type)
    })
    
    # Report Preview
    output$report_preview <- renderUI({
      req(app_data())
      
      type <- selected_type()
      kpi <- app_data()$kpi
      
      if (type == "executive") {
        tagList(
          h5(style = "color: #a5b4fc; margin-bottom: 1rem;", "Executive Summary"),
          p(class = "text-muted", paste("Report Period:", input$report_period)),
          
          div(class = "metric-row",
            span(class = "text-muted", "Total Revenue"),
            span(style = "color: #fff; font-weight: 600;", paste0("$", format_number(kpi$total_revenue)))
          ),
          div(class = "metric-row",
            span(class = "text-muted", "Net Profit"),
            span(style = "color: #fff; font-weight: 600;", paste0("$", format_number(kpi$total_profit)))
          ),
          div(class = "metric-row",
            span(class = "text-muted", "YoY Growth"),
            span(style = paste0("color: ", if(kpi$ytd_growth >= 0) "#10b981" else "#ef4444", ";"),
              paste0(ifelse(kpi$ytd_growth >= 0, "+", ""), round(kpi$ytd_growth, 1), "%"))
          ),
          div(class = "metric-row",
            span(class = "text-muted", "Transactions"),
            span(style = "color: #fff;", format(kpi$total_transactions, big.mark = ","))
          ),
          div(class = "metric-row",
            span(class = "text-muted", "Avg Order Value"),
            span(style = "color: #fff;", paste0("$", format(round(kpi$avg_order_value), big.mark = ",")))
          ),
          div(class = "metric-row",
            span(class = "text-muted", "Avg Margin"),
            span(style = "color: #fff;", paste0(round(kpi$avg_margin, 1), "%"))
          )
        )
      } else if (type == "sales") {
        cat_data <- app_data()$category_metrics
        tagList(
          h5(style = "color: #a5b4fc; margin-bottom: 1rem;", "Sales Report"),
          p(class = "text-muted", "Revenue by Category"),
          
          lapply(1:nrow(cat_data), function(i) {
            div(class = "metric-row",
              span(class = "text-muted", cat_data$category[i]),
              span(style = "color: #fff;", paste0("$", format_number(cat_data$total_revenue[i])))
            )
          })
        )
      } else if (type == "products") {
        products <- head(app_data()$products[order(-total_revenue)], 5)
        tagList(
          h5(style = "color: #a5b4fc; margin-bottom: 1rem;", "Product Report"),
          p(class = "text-muted", "Top 5 Products"),
          
          lapply(1:nrow(products), function(i) {
            div(class = "metric-row",
              span(class = "text-muted", products$product_name[i]),
              span(style = "color: #fff;", paste0("$", format_number(products$total_revenue[i])))
            )
          })
        )
      } else if (type == "customers") {
        customers <- app_data()$customers
        tagList(
          h5(style = "color: #a5b4fc; margin-bottom: 1rem;", "Customer Report"),
          
          div(class = "metric-row",
            span(class = "text-muted", "Total Customers"),
            span(style = "color: #fff;", format(nrow(customers), big.mark = ","))
          ),
          div(class = "metric-row",
            span(class = "text-muted", "Avg Satisfaction"),
            span(style = "color: #fff;", paste0(round(mean(customers$satisfaction_score), 1), "/5"))
          ),
          div(class = "metric-row",
            span(class = "text-muted", "Avg NPS Score"),
            span(style = "color: #fff;", round(mean(customers$nps_score)))
          ),
          div(class = "metric-row",
            span(class = "text-muted", "Avg Lifetime Value"),
            span(style = "color: #fff;", paste0("$", format_number(mean(customers$lifetime_value))))
          )
        )
      } else if (type == "regional") {
        regional <- app_data()$regional_metrics
        tagList(
          h5(style = "color: #a5b4fc; margin-bottom: 1rem;", "Regional Report"),
          
          lapply(1:nrow(regional), function(i) {
            div(class = "metric-row",
              span(class = "text-muted", regional$region[i]),
              div(
                span(style = "color: #fff;", paste0("$", format_number(regional$total_revenue[i]))),
                span(class = "text-muted ms-2", paste0("(", regional$revenue_share[i], "%)"))
              )
            )
          })
        )
      } else {
        tagList(
          h5(style = "color: #a5b4fc; margin-bottom: 1rem;", "Trends Report"),
          p(class = "text-muted", "Historical performance trends and patterns."),
          p(style = "color: rgba(255,255,255,0.6);", 
            "This report includes time-series analysis, seasonal patterns, and growth trends.")
        )
      }
    })
    
    # Generate Report
    observeEvent(input$generate, {
      withProgress(message = "Generating report...", {
        Sys.sleep(1)
      })
      
      type_names <- c(
        "executive" = "Executive Summary",
        "sales" = "Sales Report",
        "products" = "Product Report",
        "customers" = "Customer Report",
        "regional" = "Regional Report",
        "trends" = "Trends Report"
      )
      
      new_report <- list(
        name = type_names[selected_type()],
        time = format(Sys.time(), "%H:%M"),
        date = format(Sys.Date(), "%b %d")
      )
      
      current <- report_history()
      report_history(c(list(new_report), head(current, 4)))
      
      showNotification("Report generated successfully!", type = "message")
    })
    
    # Recent Reports
    output$recent_reports <- renderUI({
      history <- report_history()
      
      if (length(history) == 0) {
        return(p(class = "text-muted small", "No reports generated yet"))
      }
      
      tagList(
        lapply(history, function(r) {
          div(
            class = "d-flex justify-content-between align-items-center py-2",
            style = "border-bottom: 1px solid rgba(255,255,255,0.05);",
            div(
              div(style = "color: #fff; font-size: 0.85rem;", r$name),
              div(class = "text-muted small", paste(r$date, r$time))
            ),
            icon("check-circle", style = "color: #10b981;")
          )
        })
      )
    })
    
    # Download
    output$download <- downloadHandler(
      filename = function() {
        ext <- switch(input$report_format, "pdf" = "txt", "xlsx" = "csv", "csv" = "csv")
        paste0("report_", Sys.Date(), ".", ext)
      },
      content = function(file) {
        req(app_data())
        
        if (input$report_format == "csv" || input$report_format == "xlsx") {
          fwrite(app_data()$sales, file)
        } else {
          writeLines(c(
            "QUANTUM ANALYTICS REPORT",
            paste("Generated:", Sys.time()),
            paste("Type:", selected_type()),
            "",
            "This is a demo export. Full PDF generation requires additional setup."
          ), file)
        }
      }
    )
    
  })
}
