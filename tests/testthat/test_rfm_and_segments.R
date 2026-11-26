# tests/testthat/test_rfm_and_segments.R
source(here::here("R", "kpi_functions.R"))

test_that("calc_rfm computes recency, frequency, monetary and assigns valid segments", {
  df <- data.frame(
    order_id = paste0("ORD-", 1:8),
    order_date = as.Date(c(
      "2024-01-01", "2024-01-10", "2024-01-15", # C-1: 3 orders, max Jan 15, rev 600
      "2024-01-05", # C-2: 1 order, max Jan 5, rev 100
      "2024-01-20", "2024-01-25", # C-3: 2 orders, max Jan 25, rev 800
      "2024-01-02", "2024-01-03"  # C-4: 2 orders, max Jan 3, rev 250
    )),
    customer_id = c("C-1", "C-1", "C-1", "C-2", "C-3", "C-3", "C-4", "C-4"),
    revenue = c(200, 200, 200, 100, 400, 400, 100, 150),
    stringsAsFactors = FALSE
  )

  ref_date <- as.Date("2024-01-30")
  rfm_res <- calc_rfm(df, reference_date = ref_date)

  cust_rfm <- rfm_res$customer_rfm
  expect_equal(nrow(cust_rfm), 4)

  # Check C-3 recency = 30 - 25 = 5 days, freq = 2, monetary = 800
  c3 <- cust_rfm[cust_rfm$customer_id == "C-3", ]
  expect_equal(c3$recency_days, 5L)
  expect_equal(c3$frequency_orders, 2L)
  expect_equal(c3$monetary_revenue, 800.0)

  # Check tiers
  tier_summary <- rfm_res$tier_summary
  expect_true(nrow(tier_summary) > 0)
  expect_equal(sum(tier_summary$customer_count), 4)
  expect_equal(sum(tier_summary$total_revenue), sum(df$revenue))
})

test_that("calc_new_vs_returning correctly distinguishes customer status", {
  history_df <- data.frame(
    customer_id = c("C-1", "C-2", "C-3"),
    order_date = as.Date(c("2024-01-01", "2024-02-01", "2024-03-01")),
    order_id = c("ORD-1", "ORD-2", "ORD-3"),
    revenue = c(100, 150, 200),
    stringsAsFactors = FALSE
  )

  # In March: C-1 makes another purchase (Returning), C-3 makes first purchase (New)
  march_df <- data.frame(
    customer_id = c("C-1", "C-3"),
    order_date = as.Date(c("2024-03-05", "2024-03-01")),
    order_id = c("ORD-4", "ORD-3"),
    revenue = c(120, 200),
    stringsAsFactors = FALSE
  )

  nvr <- calc_new_vs_returning(march_df, full_df = history_df)
  expect_equal(nrow(nvr), 2)

  new_row <- nvr[nvr$customer_type == "New Customers", ]
  ret_row <- nvr[nvr$customer_type == "Returning Customers", ]

  expect_equal(new_row$customers, 1L) # C-3
  expect_equal(ret_row$customers, 1L) # C-1
  expect_equal(new_row$revenue, 200.0)
  expect_equal(ret_row$revenue, 120.0)
})

test_that("calc_category_breakdown aggregates accurately and sums to 100% share", {
  df <- data.frame(
    category = c("Electronics", "Electronics", "Apparel", "Furniture"),
    revenue = c(500, 300, 200, 1000),
    quantity = c(2, 1, 4, 2),
    profit_estimate = c(150, 90, 80, 400),
    order_id = paste0("ORD-", 1:4),
    stringsAsFactors = FALSE
  )

  cat_df <- calc_category_breakdown(df)
  expect_equal(nrow(cat_df), 3)
  expect_equal(sum(cat_df$revenue), 2000.0)
  expect_equal(round(sum(cat_df$share_pct), 0), 100)
  expect_equal(cat_df$category[1], "Furniture") # Highest revenue
})

test_that("calc_geography_summary correctly aggregates regional and country metrics", {
  df <- data.frame(
    region = c("Europe", "Europe", "North America"),
    country = c("Germany", "France", "USA"),
    revenue = c(400, 600, 1000),
    customer_id = c("C-1", "C-2", "C-3"),
    order_id = paste0("ORD-", 1:3),
    stringsAsFactors = FALSE
  )

  reg_summary <- calc_geography_summary(df, level = "region")
  expect_equal(nrow(reg_summary), 2)
  expect_equal(reg_summary$location[1], "Europe") # 1000 vs 1000, but 2 orders

  country_summary <- calc_geography_summary(df, level = "country")
  expect_equal(nrow(country_summary), 3)
  expect_equal(country_summary$location[1], "USA")
  expect_equal(country_summary$revenue[1], 1000.0)
})
