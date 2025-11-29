# ============================================================================
# QUANTUM ANALYTICS - Data Processing Utilities
# Advanced data manipulation using data.table
# ============================================================================

library(data.table)
library(lubridate)

# ============================================================================
# Generate Comprehensive Demo Dataset
# ============================================================================

generate_demo_data <- function() {
  
  set.seed(2024)
  
  # Date range: 3 years of data
  start_date <- as.Date("2022-01-01")
  end_date <- as.Date("2024-11-30")
  date_seq <- seq(start_date, end_date, by = "day")
  n_days <- length(date_seq)
  
  # Product categories and regions
  categories <- c("Electronics", "Software", "Services", "Hardware", "Consulting")
  regions <- c("North America", "Europe", "Asia Pacific", "Latin America", "Middle East")
  channels <- c("Direct", "Partner", "Online", "Retail", "Enterprise")
  segments <- c("Enterprise", "SMB", "Consumer", "Government", "Education")
  
  # ============================================================================
  # Sales Transactions Data
  # ============================================================================
  
  n_transactions <- 50000
  
  sales_dt <- data.table(
    transaction_id = sprintf("TXN-%06d", 1:n_transactions),
    date = sample(date_seq, n_transactions, replace = TRUE),
    category = sample(categories, n_transactions, replace = TRUE, 
                      prob = c(0.25, 0.20, 0.20, 0.20, 0.15)),
    region = sample(regions, n_transactions, replace = TRUE,
                    prob = c(0.35, 0.30, 0.20, 0.10, 0.05)),
    channel = sample(channels, n_transactions, replace = TRUE,
                     prob = c(0.25, 0.20, 0.30, 0.15, 0.10)),
    segment = sample(segments, n_transactions, replace = TRUE,
                     prob = c(0.30, 0.25, 0.25, 0.12, 0.08)),
    quantity = sample(1:20, n_transactions, replace = TRUE),
    unit_price = round(runif(n_transactions, 50, 5000), 2)
  )
  
  # Calculate derived columns
  sales_dt[, `:=`(
    revenue = quantity * unit_price,
    year = year(date),
    month = month(date),
    quarter = quarter(date),
    week = isoweek(date),
    day_of_week = wday(date, label = TRUE),
    is_weekend = wday(date) %in% c(1, 7)
  )]
  
  # Add seasonal patterns
  sales_dt[, seasonal_factor := 1 + 0.3 * sin(2 * pi * month / 12)]
  sales_dt[, revenue := round(revenue * seasonal_factor, 2)]
  
  # Add growth trend over time
  sales_dt[, days_from_start := as.numeric(date - min(date))]
  sales_dt[, trend_factor := 1 + (days_from_start / max(days_from_start)) * 0.4]
  sales_dt[, revenue := round(revenue * trend_factor, 2)]
  
  # Add cost and profit
  sales_dt[, `:=`(
    cost = round(revenue * runif(.N, 0.4, 0.7), 2),
    discount = round(revenue * runif(.N, 0, 0.15), 2)
  )]
  sales_dt[, profit := revenue - cost - discount]
  sales_dt[, margin := round(profit / revenue * 100, 1)]
  
  # Clean up helper columns
  sales_dt[, c("seasonal_factor", "days_from_start", "trend_factor") := NULL]
  
  setkey(sales_dt, date)
  
  # ============================================================================
  # Customer Data
  # ============================================================================
  
  n_customers <- 5000
  
  customers_dt <- data.table(
    customer_id = sprintf("CUST-%05d", 1:n_customers),
    company_name = paste("Company", 1:n_customers),
    segment = sample(segments, n_customers, replace = TRUE,
                     prob = c(0.30, 0.25, 0.25, 0.12, 0.08)),
    region = sample(regions, n_customers, replace = TRUE,
                    prob = c(0.35, 0.30, 0.20, 0.10, 0.05)),
    acquisition_date = sample(date_seq[1:365], n_customers, replace = TRUE),
    lifetime_value = round(runif(n_customers, 1000, 500000), 2),
    satisfaction_score = round(runif(n_customers, 3.0, 5.0), 1),
    churn_risk = round(runif(n_customers, 0, 1), 2),
    nps_score = sample(-100:100, n_customers, replace = TRUE)
  )
  
  customers_dt[, customer_tier := fcase(
    lifetime_value >= 200000, "Platinum",
    lifetime_value >= 100000, "Gold",
    lifetime_value >= 50000, "Silver",
    default = "Bronze"
  )]
  
  setkey(customers_dt, customer_id)
  
  # ============================================================================
  # Product Performance Data
  # ============================================================================
  
  n_products <- 200
  
  products_dt <- data.table(
    product_id = sprintf("PROD-%04d", 1:n_products),
    product_name = paste("Product", LETTERS[((1:n_products - 1) %% 26) + 1], 
                         ceiling(1:n_products / 26)),
    category = sample(categories, n_products, replace = TRUE),
    launch_date = sample(date_seq[1:730], n_products, replace = TRUE),
    base_price = round(runif(n_products, 100, 10000), 2),
    units_sold = sample(100:50000, n_products),
    return_rate = round(runif(n_products, 0.01, 0.15), 3),
    rating = round(runif(n_products, 3.0, 5.0), 1),
    review_count = sample(10:5000, n_products)
  )
  
  products_dt[, total_revenue := round(base_price * units_sold * (1 - return_rate), 2)]
  products_dt[, performance_score := round(
    (rating / 5) * 0.3 + 
    (pmin(review_count, 1000) / 1000) * 0.2 +
    (pmin(total_revenue, 1e7) / 1e7) * 0.5,
    3
  )]
  
  setkey(products_dt, product_id)
  
  # ============================================================================
  # Time Series Metrics (Daily Aggregates)
  # ============================================================================
  
  daily_metrics_dt <- sales_dt[, .(
    total_revenue = sum(revenue),
    total_profit = sum(profit),
    transactions = .N,
    avg_order_value = mean(revenue),
    unique_categories = uniqueN(category),
    unique_regions = uniqueN(region)
  ), by = date]
  
  setkey(daily_metrics_dt, date)
  
  # Add rolling metrics
  daily_metrics_dt[, `:=`(
    revenue_7d_avg = frollmean(total_revenue, 7, align = "right"),
    revenue_30d_avg = frollmean(total_revenue, 30, align = "right"),
    profit_7d_avg = frollmean(total_profit, 7, align = "right")
  )]
  
  # ============================================================================
  # Monthly Aggregates
  # ============================================================================
  
  monthly_metrics_dt <- sales_dt[, .(
    total_revenue = sum(revenue),
    total_profit = sum(profit),
    total_cost = sum(cost),
    transactions = .N,
    avg_order_value = mean(revenue),
    avg_margin = mean(margin)
  ), by = .(year, month)]
  
  monthly_metrics_dt[, date := as.Date(paste(year, month, "01", sep = "-"))]
  setkey(monthly_metrics_dt, date)
  
  # Calculate MoM growth
  monthly_metrics_dt[, `:=`(
    revenue_growth = (total_revenue / shift(total_revenue) - 1) * 100,
    profit_growth = (total_profit / shift(total_profit) - 1) * 100
  )]
  
  # ============================================================================
  # Category Performance
  # ============================================================================
  
  category_metrics_dt <- sales_dt[, .(
    total_revenue = sum(revenue),
    total_profit = sum(profit),
    transactions = .N,
    avg_order_value = mean(revenue),
    avg_margin = mean(margin),
    unique_customers = uniqueN(transaction_id)
  ), by = category]
  
  category_metrics_dt[, revenue_share := round(total_revenue / sum(total_revenue) * 100, 1)]
  setorder(category_metrics_dt, -total_revenue)
  
  # ============================================================================
  # Regional Performance
  # ============================================================================
  
  regional_metrics_dt <- sales_dt[, .(
    total_revenue = sum(revenue),
    total_profit = sum(profit),
    transactions = .N,
    avg_order_value = mean(revenue),
    avg_margin = mean(margin)
  ), by = region]
  
  regional_metrics_dt[, revenue_share := round(total_revenue / sum(total_revenue) * 100, 1)]
  setorder(regional_metrics_dt, -total_revenue)
  
  # ============================================================================
  # KPI Summary
  # ============================================================================
  
  current_year <- year(end_date)
  current_month <- month(end_date)
  
  kpi_summary <- list(
    total_revenue = sales_dt[year == current_year, sum(revenue)],
    total_profit = sales_dt[year == current_year, sum(profit)],
    total_transactions = sales_dt[year == current_year, .N],
    avg_order_value = sales_dt[year == current_year, mean(revenue)],
    avg_margin = sales_dt[year == current_year, mean(margin)],
    total_customers = n_customers,
    avg_satisfaction = mean(customers_dt$satisfaction_score),
    total_products = n_products,
    ytd_growth = {
      current <- sales_dt[year == current_year, sum(revenue)]
      previous <- sales_dt[year == current_year - 1, sum(revenue)]
      round((current / previous - 1) * 100, 1)
    },
    mtd_revenue = sales_dt[year == current_year & month == current_month, sum(revenue)]
  )
  
  # ============================================================================
  # Return all datasets
  # ============================================================================
  
  list(
    sales = sales_dt,
    customers = customers_dt,
    products = products_dt,
    daily_metrics = daily_metrics_dt,
    monthly_metrics = monthly_metrics_dt,
    category_metrics = category_metrics_dt,
    regional_metrics = regional_metrics_dt,
    kpi = kpi_summary,
    metadata = list(
      date_range = c(start_date, end_date),
      categories = categories,
      regions = regions,
      channels = channels,
      segments = segments,
      generated_at = Sys.time()
    )
  )
}

# ============================================================================
# Data Aggregation Utilities
# ============================================================================

#' Aggregate sales data by specified dimensions
#' @param dt data.table of sales
#' @param by character vector of grouping columns
#' @return aggregated data.table
aggregate_sales <- function(dt, by = c("date")) {
  dt[, .(
    revenue = sum(revenue),
    profit = sum(profit),
    cost = sum(cost),
    transactions = .N,
    avg_order = mean(revenue),
    avg_margin = mean(margin)
  ), by = by]
}

#' Calculate growth rate between periods
#' @param current numeric, current period value
#' @param previous numeric, previous period value
#' @return numeric growth rate as percentage
calculate_growth <- function(current, previous) {
  if (is.null(previous) || previous == 0) return(NA_real_)
  round((current / previous - 1) * 100, 2)
}

#' Apply rolling calculations to time series
#' @param dt data.table with date column
#' @param value_col character, column to calculate rolling metrics
#' @param windows numeric vector of window sizes
#' @return data.table with added rolling columns
add_rolling_metrics <- function(dt, value_col, windows = c(7, 14, 30)) {
  dt <- copy(dt)
  for (w in windows) {
    col_name <- paste0(value_col, "_", w, "d_avg")
    dt[, (col_name) := frollmean(get(value_col), w, align = "right")]
  }
  dt
}

#' Detect anomalies using IQR method
#' @param x numeric vector
#' @param threshold numeric, IQR multiplier (default 1.5)
#' @return logical vector indicating anomalies
detect_anomalies <- function(x, threshold = 1.5) {
  q1 <- quantile(x, 0.25, na.rm = TRUE)
  q3 <- quantile(x, 0.75, na.rm = TRUE)
  iqr <- q3 - q1
  lower <- q1 - threshold * iqr
  upper <- q3 + threshold * iqr
  x < lower | x > upper
}

#' Calculate moving correlation between two series
#' @param x numeric vector
#' @param y numeric vector
#' @param window integer, window size
#' @return numeric vector of rolling correlations
rolling_correlation <- function(x, y, window = 30) {
  n <- length(x)
  result <- rep(NA_real_, n)
  for (i in window:n) {
    idx <- (i - window + 1):i
    result[i] <- cor(x[idx], y[idx], use = "complete.obs")
  }
  result
}

# ============================================================================
# Formatting Utilities
# ============================================================================

#' Format number with appropriate suffix (K, M, B)
#' @param x numeric value or vector
#' @param digits integer, decimal places
#' @return character formatted number(s)
format_number <- function(x, digits = 1) {
  # Handle vectors
  if (length(x) > 1) {
    return(sapply(x, format_number, digits = digits))
  }
  
  # Handle single values
 if (is.na(x) || is.null(x)) return("N/A")
  
  x <- as.numeric(x)
  if (abs(x) >= 1e9) {
    paste0(round(x / 1e9, digits), "B")
  } else if (abs(x) >= 1e6) {
    paste0(round(x / 1e6, digits), "M")
  } else if (abs(x) >= 1e3) {
    paste0(round(x / 1e3, digits), "K")
  } else {
    as.character(round(x, digits))
  }
}

#' Format as currency
#' @param x numeric value or vector
#' @param currency character, currency symbol
#' @return character formatted currency
format_currency <- function(x, currency = "$") {
  # Handle vectors
  if (length(x) > 1) {
    return(sapply(x, function(val) paste0(currency, format_number(val))))
  }
  paste0(currency, format_number(x))
}

#' Format as percentage
#' @param x numeric value or vector (0-100 scale)
#' @param digits integer, decimal places
#' @return character formatted percentage
format_percent <- function(x, digits = 1) {
  # Handle vectors
  if (length(x) > 1) {
    return(sapply(x, format_percent, digits = digits))
  }
  
  if (is.na(x) || is.null(x)) return("N/A")
  paste0(round(x, digits), "%")
}

#' Create trend indicator (up/down arrow)
#' @param value numeric, current value
#' @param previous numeric, previous value
#' @return list with direction and formatted change
trend_indicator <- function(value, previous) {
  if (is.na(value) || is.na(previous) || previous == 0) {
    return(list(direction = "neutral", change = "N/A", icon = "minus"))
  }
  
  change <- (value / previous - 1) * 100
  
  if (change > 0) {
    list(direction = "up", change = paste0("+", round(change, 1), "%"), icon = "arrow-up")
  } else if (change < 0) {
    list(direction = "down", change = paste0(round(change, 1), "%"), icon = "arrow-down")
  } else {
    list(direction = "neutral", change = "0%", icon = "minus")
  }
}

