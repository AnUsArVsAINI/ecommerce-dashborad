# tests/testthat/test_data_prep.R
source(here::here("R", "data_prep.R"))

test_that("clean_sales_data handles empty input gracefully", {
  res_null <- clean_sales_data(NULL)
  expect_equal(nrow(res_null), 0)
  expect_true("revenue" %in% names(res_null))
  expect_true("profit_estimate" %in% names(res_null))

  res_empty <- clean_sales_data(data.frame())
  expect_equal(nrow(res_empty), 0)
})

test_that("clean_sales_data removes exact duplicates", {
  raw <- data.frame(
    order_id = c("ORD-1", "ORD-1", "ORD-2"),
    order_date = c("2024-01-01", "2024-01-01", "2024-01-02"),
    customer_id = c("C-1", "C-1", "C-2"),
    customer_segment = c("Consumer", "Consumer", "Corporate"),
    product_id = c("P-1", "P-1", "P-2"),
    product_name = c("Widget", "Widget", "Gadget"),
    category = c("Electronics", "Electronics", "Furniture"),
    region = c("North America", "North America", "Europe"),
    country = c("USA", "USA", "UK"),
    quantity = c(2, 2, 1),
    unit_price = c(100, 100, 200),
    discount = c(0.1, 0.1, 0),
    payment_method = c("Credit Card", "Credit Card", "PayPal"),
    shipping_cost = c(10, 10, 15),
    order_status = c("Completed", "Completed", "Completed"),
    stringsAsFactors = FALSE
  )

  cleaned <- clean_sales_data(raw)
  expect_equal(nrow(cleaned), 2)
  expect_equal(cleaned$order_id, c("ORD-1", "ORD-2"))
})

test_that("clean_sales_data filters out negative and zero quantities and prices", {
  raw <- data.frame(
    order_id = c("ORD-1", "ORD-2", "ORD-3", "ORD-4"),
    order_date = c("2024-01-01", "2024-01-02", "2024-01-03", "2024-01-04"),
    customer_id = c("C-1", "C-2", "C-3", "C-4"),
    quantity = c(5, 0, -2, 3),
    unit_price = c(50, 50, 50, -10),
    stringsAsFactors = FALSE
  )

  cleaned <- clean_sales_data(raw)
  expect_equal(nrow(cleaned), 1)
  expect_equal(cleaned$order_id, "ORD-1")
})

test_that("clean_sales_data parses dates and computes correct derived fields", {
  raw <- data.frame(
    order_id = "ORD-100",
    order_date = "2024/05/15",
    customer_id = "C-50",
    customer_segment = "Consumer",
    product_id = "P-10",
    product_name = "Desk Chair",
    category = "Furniture",
    region = "Europe",
    country = "Germany",
    quantity = 2,
    unit_price = 200.0,
    discount = 0.10,
    shipping_cost = 20.0,
    order_status = "completed",
    stringsAsFactors = FALSE
  )

  cleaned <- clean_sales_data(raw)
  expect_equal(nrow(cleaned), 1)
  expect_equal(cleaned$order_date, as.Date("2024-05-15"))
  # revenue = 2 * 200 * (1 - 0.10) = 360.0
  expect_equal(cleaned$revenue, 360.0)
  # Furniture margin = 0.38, profit = 360 * 0.38 - 20 * 0.15 = 136.8 - 3.0 = 133.8
  expect_equal(cleaned$profit_estimate, 133.8)
  expect_equal(cleaned$year, 2024L)
  expect_equal(cleaned$quarter, "Q2")
  expect_equal(cleaned$month, "2024-05")
  expect_equal(cleaned$month_name, "May")
  expect_equal(cleaned$weekday, "Wednesday")
  expect_equal(cleaned$order_status, "Completed")
})

test_that("clean_sales_data clamps discount and shipping cost", {
  raw <- data.frame(
    order_id = c("ORD-1", "ORD-2", "ORD-3"),
    order_date = c("2024-01-01", "2024-01-02", "2024-01-03"),
    customer_id = c("C-1", "C-2", "C-3"),
    quantity = c(1, 1, 1),
    unit_price = c(100, 100, 100),
    discount = c(-0.5, 1.5, NA),
    shipping_cost = c(-10, 5, NA),
    stringsAsFactors = FALSE
  )

  cleaned <- clean_sales_data(raw)
  expect_equal(cleaned$discount, c(0, 1, 0))
  expect_equal(cleaned$shipping_cost, c(0, 5, 0))
})
