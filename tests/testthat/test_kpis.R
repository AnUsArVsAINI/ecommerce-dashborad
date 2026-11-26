# tests/testthat/test_kpis.R
source(here::here("R", "kpi_functions.R"))

# Create mock sales data fixture
create_mock_sales <- function() {
  data.frame(
    order_id = c("ORD-1", "ORD-2", "ORD-3", "ORD-4", "ORD-5"),
    order_date = as.Date(c("2024-01-05", "2024-01-10", "2024-01-15", "2024-01-20", "2024-02-05")),
    customer_id = c("C-1", "C-2", "C-1", "C-3", "C-2"),
    customer_segment = c("Consumer", "Corporate", "Consumer", "Home Office", "Corporate"),
    product_name = c("Mouse", "Chair", "Keyboard", "Desk", "Mouse"),
    category = c("Electronics", "Furniture", "Electronics", "Furniture", "Electronics"),
    quantity = c(2, 1, 1, 1, 3),
    revenue = c(100.0, 300.0, 80.0, 500.0, 150.0),
    order_status = c("Completed", "Completed", "Returned", "Completed", "Cancelled"),
    stringsAsFactors = FALSE
  )
}

test_that("calc_total_revenue accurately sums revenue", {
  df <- create_mock_sales()
  # Total: 100 + 300 + 80 + 500 + 150 = 1130.0
  expect_equal(calc_total_revenue(df), 1130.0)

  # Completed only: 100 + 300 + 500 = 900.0
  expect_equal(calc_total_revenue(df, only_completed = TRUE), 900.0)

  # Empty data frame
  expect_equal(calc_total_revenue(data.frame()), 0.0)
})

test_that("calc_total_orders accurately counts unique orders", {
  df <- create_mock_sales()
  expect_equal(calc_total_orders(df), 5L)

  # Duplicate order_id row
  df_dup <- rbind(df, df[1, ])
  expect_equal(calc_total_orders(df_dup), 5L)

  expect_equal(calc_total_orders(NULL), 0L)
})

test_that("calc_aov correctly calculates average order value", {
  df <- create_mock_sales()
  # 1130 / 5 = 226.0
  expect_equal(calc_aov(df), 226.0)

  # Empty data frame handles division by zero
  expect_equal(calc_aov(data.frame()), 0.0)
})

test_that("calc_unique_customers counts distinct customers", {
  df <- create_mock_sales()
  # Customers: C-1, C-2, C-3 = 3 unique
  expect_equal(calc_unique_customers(df), 3L)
  expect_equal(calc_unique_customers(data.frame()), 0L)
})

test_that("calc_return_rate calculates correct percentage", {
  df <- create_mock_sales()
  # 1 returned out of 5 orders = 20%
  expect_equal(calc_return_rate(df), 20.0)

  # Zero returned orders
  df_no_ret <- df[df$order_status != "Returned", ]
  expect_equal(calc_return_rate(df_no_ret), 0.0)

  # Empty data frame
  expect_equal(calc_return_rate(data.frame()), 0.0)
})

test_that("calc_repeat_purchase_rate identifies repeat buyers", {
  df <- create_mock_sales()
  # Customers: C-1 has 2 orders, C-2 has 2 orders, C-3 has 1 order
  # 2 out of 3 customers are repeat = 66.7%
  expect_equal(calc_repeat_purchase_rate(df), 66.7)

  # Single order per customer
  df_single <- df[c(1, 2, 4), ]
  expect_equal(calc_repeat_purchase_rate(df_single), 0.0)

  expect_equal(calc_repeat_purchase_rate(data.frame()), 0.0)
})

test_that("calc_period_growth calculates period-over-period percentage", {
  full_df <- data.frame(
    order_id = paste0("ORD-", 1:6),
    order_date = as.Date(c(
      "2024-01-01", "2024-01-05", # Previous 10-day period (Jan 1 - Jan 10)
      "2024-01-11", "2024-01-15", "2024-01-18", "2024-01-20" # Current 10-day period (Jan 11 - Jan 20)
    )),
    revenue = c(200, 300, 300, 350, 150, 200), # Prev total: 500, Curr total: 1000
    order_status = rep("Completed", 6),
    stringsAsFactors = FALSE
  )

  curr_df <- full_df[full_df$order_date >= "2024-01-11" & full_df$order_date <= "2024-01-20", ]
  growth <- calc_period_growth(curr_df, full_df = full_df, date_range = c("2024-01-11", "2024-01-20"))

  expect_equal(growth$current_revenue, 1000.0)
  expect_equal(growth$prev_revenue, 500.0)
  # ((1000 - 500) / 500) * 100 = 100.0%
  expect_equal(growth$growth_pct, 100.0)

  # Edge case: zero previous revenue
  growth_no_prev <- calc_period_growth(curr_df, full_df = curr_df, date_range = c("2024-01-11", "2024-01-20"))
  expect_equal(growth_no_prev$growth_pct, 100.0)
})
