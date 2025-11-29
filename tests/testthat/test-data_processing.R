# ============================================================================
# Unit Tests for Data Processing Utilities
# Using testthat framework
# ============================================================================

library(testthat)
library(data.table)

# Source the utilities
source("../../utils/data_processing.R")

# ============================================================================
# Test: generate_demo_data
# ============================================================================

test_that("generate_demo_data returns complete data structure", {
  data <- generate_demo_data()
  
  # Check that all expected datasets are present

  expect_true("sales" %in% names(data))
  expect_true("customers" %in% names(data))
  expect_true("products" %in% names(data))
  expect_true("daily_metrics" %in% names(data))
  expect_true("monthly_metrics" %in% names(data))
  expect_true("category_metrics" %in% names(data))
  expect_true("regional_metrics" %in% names(data))
  expect_true("kpi" %in% names(data))
  expect_true("metadata" %in% names(data))
})

test_that("sales data has correct structure", {
  data <- generate_demo_data()
  sales <- data$sales
  
  # Check data.table

  expect_s3_class(sales, "data.table")
  
  # Check required columns
  expected_cols <- c("transaction_id", "date", "category", "region", 
                     "channel", "segment", "quantity", "unit_price",
                     "revenue", "profit", "margin")
  expect_true(all(expected_cols %in% names(sales)))
  
  # Check data types
  expect_type(sales$transaction_id, "character")
  expect_s3_class(sales$date, "Date")
  expect_type(sales$revenue, "double")
})

test_that("sales data has reasonable values", {
  data <- generate_demo_data()
  sales <- data$sales
  
  # Check positive values

  expect_true(all(sales$quantity > 0))
  expect_true(all(sales$unit_price > 0))
  expect_true(all(sales$revenue > 0))
  
  # Check margin is in reasonable range

  expect_true(all(sales$margin >= -100 & sales$margin <= 100))
})

# ============================================================================
# Test: format_number
# ============================================================================

test_that("format_number handles various magnitudes", {
  expect_equal(format_number(1234567890), "1.2B")
  expect_equal(format_number(1234567), "1.2M")
  expect_equal(format_number(1234), "1.2K")
  expect_equal(format_number(123), "123")
})

test_that("format_number handles NA values", {
  expect_equal(format_number(NA), "N/A")
})

test_that("format_number respects digits parameter", {
  expect_equal(format_number(1234567, digits = 2), "1.23M")
  expect_equal(format_number(1234567890, digits = 0), "1B")
})

# ============================================================================
# Test: format_currency
# ============================================================================

test_that("format_currency adds currency symbol", {
  expect_equal(format_currency(1000000), "$1M")
  expect_equal(format_currency(1000000, currency = "EUR"), "EUR1M")
})

# ============================================================================
# Test: format_percent
# ============================================================================

test_that("format_percent formats correctly", {
  expect_equal(format_percent(15.5), "15.5%")
  expect_equal(format_percent(15.555, digits = 2), "15.56%")
  expect_equal(format_percent(NA), "N/A")
})

# ============================================================================
# Test: calculate_growth
# ============================================================================

test_that("calculate_growth computes correct values", {
  expect_equal(calculate_growth(110, 100), 10)
  expect_equal(calculate_growth(90, 100), -10)
  expect_equal(calculate_growth(100, 100), 0)
})
  
test_that("calculate_growth handles edge cases", {
  expect_true(is.na(calculate_growth(100, 0)))
  expect_true(is.na(calculate_growth(100, NULL)))
})

# ============================================================================
# Test: aggregate_sales
# ============================================================================

test_that("aggregate_sales groups correctly", {
  data <- generate_demo_data()
  
  # Aggregate by date
  daily_agg <- aggregate_sales(data$sales, by = "date")
  expect_s3_class(daily_agg, "data.table")
  expect_true("revenue" %in% names(daily_agg))
  expect_true("profit" %in% names(daily_agg))
  
  # Aggregate by category
  cat_agg <- aggregate_sales(data$sales, by = "category")
  expect_equal(nrow(cat_agg), 5)  # 5 categories
})

# ============================================================================
# Test: detect_anomalies
# ============================================================================

test_that("detect_anomalies identifies outliers", {
  # Normal data with one outlier
  x <- c(rep(50, 100), 200)
  anomalies <- detect_anomalies(x)
  
  expect_true(anomalies[101])  # The outlier should be detected
  expect_true(sum(anomalies) >= 1)
})

# ============================================================================
# Test: trend_indicator
# ============================================================================

test_that("trend_indicator returns correct direction", {
  result_up <- trend_indicator(110, 100)
  expect_equal(result_up$direction, "up")
  expect_equal(result_up$icon, "arrow-up")
  
  result_down <- trend_indicator(90, 100)
  expect_equal(result_down$direction, "down")
  expect_equal(result_down$icon, "arrow-down")
  
  result_neutral <- trend_indicator(100, 100)
  expect_equal(result_neutral$direction, "neutral")
})

test_that("trend_indicator handles NA values", {
  result <- trend_indicator(NA, 100)
  expect_equal(result$change, "N/A")
  
  result2 <- trend_indicator(100, NA)
  expect_equal(result2$change, "N/A")
})

# ============================================================================
# Test: Data Integrity
# ============================================================================

test_that("customer data has valid tiers", {
  data <- generate_demo_data()
  customers <- data$customers
  
  valid_tiers <- c("Platinum", "Gold", "Silver", "Bronze")
  expect_true(all(customers$customer_tier %in% valid_tiers))
})

test_that("product ratings are in valid range", {
  data <- generate_demo_data()
  products <- data$products
  
  expect_true(all(products$rating >= 1 & products$rating <= 5))
})

test_that("KPI summary contains all required metrics", {
  data <- generate_demo_data()
  kpi <- data$kpi
  
  required_metrics <- c("total_revenue", "total_profit", "total_transactions",
                        "avg_order_value", "avg_margin", "ytd_growth")
  expect_true(all(required_metrics %in% names(kpi)))
})

# ============================================================================
# Test: Rolling Metrics
# ============================================================================

test_that("add_rolling_metrics creates correct columns", {
  dt <- data.table(
    date = seq(as.Date("2024-01-01"), by = "day", length.out = 100),
    value = rnorm(100, 100, 10)
  )
  
  result <- add_rolling_metrics(dt, "value", windows = c(7, 14))
  
  expect_true("value_7d_avg" %in% names(result))
  expect_true("value_14d_avg" %in% names(result))
  
  # First few rows should be NA (not enough data for window)
  expect_true(is.na(result$value_7d_avg[1]))
  expect_false(is.na(result$value_7d_avg[10]))
})

