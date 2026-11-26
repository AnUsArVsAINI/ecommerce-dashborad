# tests/testthat/test_edge_cases.R
library(dplyr)
source(here::here("R", "kpi_functions.R"))
source(here::here("R", "data_prep.R"))

test_that("KPI calculations match plain dplyr aggregations exactly", {
  raw_df <- data.frame(
    order_id = paste0("ORD-", 1:10),
    order_date = seq(as.Date("2024-01-01"), by = "day", length.out = 10),
    customer_id = paste0("CUST-", c(1, 2, 1, 3, 2, 4, 1, 5, 2, 6)),
    customer_segment = c("Consumer", "Corporate", "Consumer", "Home Office", "Corporate",
                         "Small Business", "Consumer", "Corporate", "Home Office", "Consumer"),
    product_name = paste0("Product-", 1:10),
    category = c(rep("Electronics", 5), rep("Furniture", 5)),
    quantity = c(1, 2, 3, 1, 4, 2, 1, 3, 2, 1),
    unit_price = c(100, 50, 20, 200, 30, 80, 150, 40, 90, 110),
    discount = c(0, 0.1, 0.05, 0.2, 0, 0.15, 0, 0.05, 0.1, 0),
    shipping_cost = rep(10, 10),
    order_status = c("Completed", "Completed", "Returned", "Completed", "Cancelled",
                     "Completed", "Completed", "Returned", "Completed", "Completed"),
    stringsAsFactors = FALSE
  )

  cleaned <- clean_sales_data(raw_df)

  # 1. Total Revenue cross-check with dplyr
  dplyr_rev <- cleaned %>%
    summarise(tot = round(sum(revenue), 2)) %>%
    pull(tot)
  expect_equal(calc_total_revenue(cleaned), dplyr_rev)

  # 2. Total Completed Revenue cross-check
  dplyr_comp_rev <- cleaned %>%
    filter(order_status == "Completed") %>%
    summarise(tot = round(sum(revenue), 2)) %>%
    pull(tot)
  expect_equal(calc_total_revenue(cleaned, only_completed = TRUE), dplyr_comp_rev)

  # 3. Total Orders count
  dplyr_orders <- cleaned %>%
    summarise(n = n_distinct(order_id)) %>%
    pull(n)
  expect_equal(calc_total_orders(cleaned), dplyr_orders)

  # 4. Unique Customers count
  dplyr_custs <- cleaned %>%
    summarise(n = n_distinct(customer_id)) %>%
    pull(n)
  expect_equal(calc_unique_customers(cleaned), dplyr_custs)

  # 5. Average Order Value
  dplyr_aov <- round(dplyr_rev / dplyr_orders, 2)
  expect_equal(calc_aov(cleaned), dplyr_aov)

  # 6. Return Rate %
  dplyr_returns <- cleaned %>%
    filter(order_status == "Returned") %>%
    summarise(n = n_distinct(order_id)) %>%
    pull(n)
  dplyr_ret_rate <- round((dplyr_returns / dplyr_orders) * 100, 1)
  expect_equal(calc_return_rate(cleaned), dplyr_ret_rate)
})

test_that("single-day date range works with zero warnings or errors", {
  single_day_df <- data.frame(
    order_id = "ORD-001",
    order_date = as.Date("2024-06-15"),
    customer_id = "CUST-001",
    customer_segment = "Consumer",
    product_name = "Keyboard",
    category = "Electronics",
    region = "Europe",
    country = "UK",
    quantity = 1,
    unit_price = 100.0,
    discount = 0.0,
    shipping_cost = 5.0,
    order_status = "Completed",
    revenue = 100.0,
    profit_estimate = 35.0,
    year = 2024L,
    quarter = "Q2",
    month = "2024-06",
    month_name = "Jun",
    weekday = "Saturday",
    stringsAsFactors = FALSE
  )

  expect_equal(calc_total_revenue(single_day_df), 100.0)
  expect_equal(calc_total_orders(single_day_df), 1L)
  expect_equal(calc_aov(single_day_df), 100.0)
  expect_equal(calc_unique_customers(single_day_df), 1L)
  expect_equal(calc_return_rate(single_day_df), 0.0)
  expect_equal(calc_repeat_purchase_rate(single_day_df), 0.0)

  # Period growth with single day
  growth <- calc_period_growth(single_day_df, full_df = single_day_df, date_range = c("2024-06-15", "2024-06-15"))
  expect_type(growth$growth_pct, "double")
})

test_that("zero rows / empty filter returns clean empty objects without throwing", {
  empty_df <- data.frame(
    order_id = character(0),
    order_date = as.Date(character(0)),
    customer_id = character(0),
    customer_segment = character(0),
    product_name = character(0),
    category = character(0),
    region = character(0),
    country = character(0),
    quantity = integer(0),
    unit_price = numeric(0),
    discount = numeric(0),
    revenue = numeric(0),
    profit_estimate = numeric(0),
    order_status = character(0),
    stringsAsFactors = FALSE
  )

  expect_equal(calc_total_revenue(empty_df), 0.0)
  expect_equal(calc_total_orders(empty_df), 0L)
  expect_equal(calc_aov(empty_df), 0.0)
  expect_equal(calc_unique_customers(empty_df), 0L)
  expect_equal(calc_return_rate(empty_df), 0.0)
  expect_equal(calc_repeat_purchase_rate(empty_df), 0.0)

  rfm_empty <- calc_rfm(empty_df)
  expect_equal(nrow(rfm_empty$customer_rfm), 0)
  expect_equal(nrow(rfm_empty$tier_summary), 0)

  nvr_empty <- calc_new_vs_returning(empty_df)
  expect_equal(nrow(nvr_empty), 2)
  expect_equal(sum(nvr_empty$revenue), 0)

  cat_empty <- calc_category_breakdown(empty_df)
  expect_equal(nrow(cat_empty), 0)

  geo_empty <- calc_geography_summary(empty_df, "region")
  expect_equal(nrow(geo_empty), 0)

  trend_empty <- calc_sales_trends(empty_df, "monthly")
  expect_equal(nrow(trend_empty), 0)
})

test_that("boundary discount values (0% and 100%) calculate accurately", {
  df <- data.frame(
    order_id = c("ORD-1", "ORD-2"),
    order_date = as.Date(c("2024-01-01", "2024-01-02")),
    customer_id = c("C-1", "C-2"),
    quantity = c(2, 2),
    unit_price = c(100, 100),
    discount = c(0.0, 1.0),
    shipping_cost = c(0, 0),
    order_status = c("Completed", "Completed"),
    stringsAsFactors = FALSE
  )

  cleaned <- clean_sales_data(df)
  # ORD-1: 2 * 100 * (1 - 0) = 200
  # ORD-2: 2 * 100 * (1 - 1) = 0
  expect_equal(cleaned$revenue, c(200.0, 0.0))
})
