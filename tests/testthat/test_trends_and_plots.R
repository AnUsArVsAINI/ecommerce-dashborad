# tests/testthat/test_trends_and_plots.R
source(here::here("R", "kpi_functions.R"))
source(here::here("R", "plot_functions.R"))

test_that("calc_sales_trends groups monthly, weekly, and daily correctly", {
  df <- data.frame(
    order_id = paste0("ORD-", 1:4),
    order_date = as.Date(c("2024-01-05", "2024-01-12", "2024-02-01", "2024-02-15")),
    revenue = c(100, 200, 300, 400),
    stringsAsFactors = FALSE
  )

  monthly <- calc_sales_trends(df, "monthly")
  expect_equal(nrow(monthly), 2)
  expect_equal(monthly$period, c("2024-01", "2024-02"))
  expect_equal(monthly$revenue, c(300, 700))

  weekly <- calc_sales_trends(df, "weekly")
  expect_true(nrow(weekly) >= 2)

  daily <- calc_sales_trends(df, "daily")
  expect_equal(nrow(daily), 4)
  expect_equal(sum(daily$revenue), 1000.0)
})

test_that("calc_yoy_comparison produces structured multi-year monthly grid", {
  df <- data.frame(
    order_id = paste0("ORD-", 1:4),
    order_date = as.Date(c("2024-01-15", "2024-12-10", "2025-01-20", "2025-12-05")),
    year = c(2024, 2024, 2025, 2025),
    revenue = c(500, 800, 600, 1200),
    stringsAsFactors = FALSE
  )

  yoy <- calc_yoy_comparison(df)
  # 2 years * 12 months = 24 rows
  expect_equal(nrow(yoy), 24)
  expect_equal(unique(yoy$year), c(2024, 2025))

  # Jan 2024
  jan_24 <- yoy[yoy$year == 2024 & yoy$month_num == 1, ]
  expect_equal(jan_24$revenue, 500.0)

  # Jan 2025
  jan_25 <- yoy[yoy$year == 2025 & yoy$month_num == 1, ]
  expect_equal(jan_25$revenue, 600.0)
})

test_that("plot functions generate valid plotly objects on realistic data", {
  df <- data.frame(
    order_id = paste0("ORD-", 1:3),
    order_date = as.Date(c("2024-01-01", "2024-02-01", "2024-03-01")),
    customer_id = c("C-1", "C-2", "C-3"),
    customer_segment = c("Consumer", "Corporate", "Home Office"),
    product_name = c("Mouse", "Keyboard", "Monitor"),
    category = c("Electronics", "Electronics", "Accessories"),
    quantity = c(2, 1, 1),
    unit_price = c(50, 100, 300),
    discount = c(0, 0.1, 0),
    revenue = c(100, 90, 300),
    profit_estimate = c(30, 25, 120),
    order_status = c("Completed", "Completed", "Completed"),
    stringsAsFactors = FALSE
  )

  p_trend <- plot_monthly_revenue_trend(calc_sales_trends(df, "monthly"))
  expect_s3_class(p_trend, "plotly")

  p_cat <- plot_category_bars(calc_category_breakdown(df))
  expect_s3_class(p_cat, "plotly")

  p_donut <- plot_category_share_donut(calc_category_breakdown(df))
  expect_s3_class(p_donut, "plotly")

  p_scatter <- plot_revenue_vs_quantity(df)
  expect_s3_class(p_scatter, "plotly")
})

test_that("plot functions return valid empty state widgets on zero rows", {
  empty_df <- data.frame()

  p_empty_trend <- plot_monthly_revenue_trend(empty_df)
  expect_s3_class(p_empty_trend, "plotly")

  p_empty_prods <- plot_top_products_bar(empty_df)
  expect_s3_class(p_empty_prods, "plotly")

  p_empty_cat <- plot_category_bars(empty_df)
  expect_s3_class(p_empty_cat, "plotly")

  p_empty_scatter <- plot_revenue_vs_quantity(empty_df)
  expect_s3_class(p_empty_scatter, "plotly")

  p_empty_heat <- plot_seasonality_heatmap(empty_df)
  expect_s3_class(p_empty_heat, "plotly")
})
