# tests/test_app_integration.R
# Comprehensive end-to-end integration and verification script.

library(shiny)
library(dplyr)
library(here)

source(here::here("app.R"))

cat("=======================================================\n")
cat("1. VERIFYING KPIS ON REAL CLEANED DATA AGAINST DPLYR\n")
cat("=======================================================\n")

df <- raw_sales

# 1. Total Revenue
kpi_rev <- calc_total_revenue(df)
dplyr_rev <- df %>% summarise(r = round(sum(revenue), 2)) %>% pull(r)
stopifnot(abs(kpi_rev - dplyr_rev) < 0.01)
cat(sprintf("✔ Total Revenue matches dplyr: $%.2f\n", kpi_rev))

# 2. Total Completed Revenue
kpi_comp_rev <- calc_total_revenue(df, only_completed = TRUE)
dplyr_comp_rev <- df %>% filter(order_status == "Completed") %>% summarise(r = round(sum(revenue), 2)) %>% pull(r)
stopifnot(abs(kpi_comp_rev - dplyr_comp_rev) < 0.01)
cat(sprintf("✔ Completed Revenue matches dplyr: $%.2f\n", kpi_comp_rev))

# 3. Total Orders
kpi_ord <- calc_total_orders(df)
dplyr_ord <- df %>% summarise(n = n_distinct(order_id)) %>% pull(n)
stopifnot(kpi_ord == dplyr_ord)
cat(sprintf("✔ Total Orders matches dplyr: %d\n", kpi_ord))

# 4. Average Order Value
kpi_aov <- calc_aov(df)
dplyr_aov <- round(dplyr_rev / dplyr_ord, 2)
stopifnot(abs(kpi_aov - dplyr_aov) < 0.01)
cat(sprintf("✔ AOV matches dplyr: $%.2f\n", kpi_aov))

# 5. Unique Customers
kpi_cust <- calc_unique_customers(df)
dplyr_cust <- df %>% summarise(n = n_distinct(customer_id)) %>% pull(n)
stopifnot(kpi_cust == dplyr_cust)
cat(sprintf("✔ Unique Customers matches dplyr: %d\n", kpi_cust))

# 6. Return Rate %
kpi_ret <- calc_return_rate(df)
dplyr_ret_n <- df %>% filter(order_status == "Returned") %>% summarise(n = n_distinct(order_id)) %>% pull(n)
dplyr_ret <- round((dplyr_ret_n / dplyr_ord) * 100, 1)
stopifnot(abs(kpi_ret - dplyr_ret) < 0.01)
cat(sprintf("✔ Return Rate matches dplyr: %.1f%%\n", kpi_ret))

cat("\n=======================================================\n")
cat("2. TESTING ALL SHINY MODULE SERVERS VIA testServer\n")
cat("=======================================================\n")

full_reactive <- reactive(df)
empty_reactive <- reactive(df[0, ])
date_range_reactive <- reactive(c(min_order_date, max_order_date))

# Test mod_overview_server
cat("Testing mod_overview_server...\n")
testServer(mod_overview_server, args = list(
  filtered_data = full_reactive,
  full_data = full_reactive,
  date_range = date_range_reactive
), {
  stopifnot(nzchar(output$kpi_revenue))
  stopifnot(nzchar(output$kpi_orders))
  stopifnot(nzchar(output$kpi_aov))
  stopifnot(nzchar(output$kpi_customers))
  stopifnot(nzchar(output$kpi_return_rate))
  stopifnot(nzchar(output$kpi_growth))
  stopifnot(inherits(output$plot_trend, "json"))
})

# Test mod_overview_server on empty data
testServer(mod_overview_server, args = list(
  filtered_data = empty_reactive,
  full_data = full_reactive,
  date_range = date_range_reactive
), {
  stopifnot(output$kpi_revenue == "$0.00")
  stopifnot(output$kpi_orders == "0")
  stopifnot(output$kpi_aov == "$0.00")
  stopifnot(output$kpi_customers == "0")
  stopifnot(output$kpi_return_rate == "0%")
  stopifnot(inherits(output$plot_trend, "json"))
})
cat("✔ mod_overview_server passed.\n")

# Test mod_products_server
cat("Testing mod_products_server...\n")
testServer(mod_products_server, args = list(filtered_data = full_reactive), {
  stopifnot(inherits(output$plot_top_products, "json"))
  stopifnot(inherits(output$plot_category_bars, "json"))
  stopifnot(inherits(output$plot_category_share, "json"))
  stopifnot(inherits(output$plot_scatter, "json"))
})
testServer(mod_products_server, args = list(filtered_data = empty_reactive), {
  stopifnot(inherits(output$plot_top_products, "json"))
  stopifnot(inherits(output$plot_category_bars, "json"))
  stopifnot(inherits(output$plot_category_share, "json"))
  stopifnot(inherits(output$plot_scatter, "json"))
})
cat("✔ mod_products_server passed.\n")

# Test mod_customers_server
cat("Testing mod_customers_server...\n")
testServer(mod_customers_server, args = list(filtered_data = full_reactive, full_data = full_reactive), {
  stopifnot(nzchar(output$kpi_repeat_rate))
  stopifnot(nzchar(output$kpi_cust_count))
  stopifnot(nzchar(output$kpi_top_segment))
  stopifnot(inherits(output$plot_segments, "json"))
  stopifnot(inherits(output$plot_new_vs_returning, "json"))
  stopifnot(!is.null(output$table_rfm))
})
testServer(mod_customers_server, args = list(filtered_data = empty_reactive, full_data = full_reactive), {
  stopifnot(output$kpi_repeat_rate == "0%")
  stopifnot(output$kpi_cust_count == "0")
  stopifnot(output$kpi_top_segment == "N/A")
  stopifnot(inherits(output$plot_segments, "json"))
  stopifnot(inherits(output$plot_new_vs_returning, "json"))
  stopifnot(!is.null(output$table_rfm))
})
cat("✔ mod_customers_server passed.\n")

# Test mod_geography_server
cat("Testing mod_geography_server...\n")
testServer(mod_geography_server, args = list(filtered_data = full_reactive), {
  stopifnot(nzchar(output$kpi_top_region))
  stopifnot(nzchar(output$kpi_top_country))
  stopifnot(nzchar(output$kpi_active_countries))
  stopifnot(inherits(output$plot_region, "json"))
  stopifnot(inherits(output$plot_country, "json"))
})
testServer(mod_geography_server, args = list(filtered_data = empty_reactive), {
  stopifnot(output$kpi_top_region == "N/A")
  stopifnot(output$kpi_top_country == "N/A")
  stopifnot(output$kpi_active_countries == "0")
  stopifnot(inherits(output$plot_region, "json"))
  stopifnot(inherits(output$plot_country, "json"))
})
cat("✔ mod_geography_server passed.\n")

# Test mod_trends_server
cat("Testing mod_trends_server...\n")
testServer(mod_trends_server, args = list(filtered_data = full_reactive), {
  session$setInputs(granularity = "monthly")
  stopifnot(inherits(output$plot_flexible_trend, "json"))
  session$setInputs(granularity = "weekly")
  stopifnot(inherits(output$plot_flexible_trend, "json"))
  session$setInputs(granularity = "daily")
  stopifnot(inherits(output$plot_flexible_trend, "json"))
  stopifnot(inherits(output$plot_heatmap, "json"))
  stopifnot(inherits(output$plot_yoy, "json"))
})
testServer(mod_trends_server, args = list(filtered_data = empty_reactive), {
  session$setInputs(granularity = "monthly")
  stopifnot(inherits(output$plot_flexible_trend, "json"))
  stopifnot(inherits(output$plot_heatmap, "json"))
  stopifnot(inherits(output$plot_yoy, "json"))
})
cat("✔ mod_trends_server passed.\n")

# Test mod_data_server and CSV download handler
cat("Testing mod_data_server and CSV download...\n")
testServer(mod_data_server, args = list(filtered_data = full_reactive), {
  stopifnot(grepl("19,955 Records", output$row_count_badge))
  stopifnot(!is.null(output$sales_table))

  # Test download handler
  download_path <- output$download_csv
  stopifnot(file.exists(download_path))
  downloaded_df <- read.csv(download_path, stringsAsFactors = FALSE)
  stopifnot(nrow(downloaded_df) == 19955)
  cat("✔ CSV download button generates valid file with 19,955 rows.\n")
})
cat("✔ mod_data_server passed.\n")

cat("\n=======================================================\n")
cat("3. TESTING APP-LEVEL REACTIVE FILTER COMBINATIONS\n")
cat("=======================================================\n")

testServer(server, {
  # 1. Default
  stopifnot(output$filter_count_text == "19,955 / 19,955")
  cat("✔ Default state: 19,955 / 19,955\n")

  # 2. Filter category
  session$setInputs(filter_category = "Furniture")
  cat("✔ Filter category (Furniture):", output$filter_count_text, "\n")
  stopifnot(output$filter_count_text == "4,006 / 19,955")

  # 3. Filter region
  session$setInputs(filter_region = "Europe")
  cat("✔ Filter region (Europe):", output$filter_count_text, "\n")

  # 4. Filter segment
  session$setInputs(filter_segment = "Consumer")
  cat("✔ Filter segment (Consumer):", output$filter_count_text, "\n")

  # 5. Filter status
  session$setInputs(filter_status = "Completed")
  cat("✔ Filter status (Completed):", output$filter_count_text, "\n")

  # 6. Single-day date range
  single_d <- min_order_date
  session$setInputs(
    filter_dates = c(single_d, single_d),
    filter_category = all_categories,
    filter_region = all_regions,
    filter_segment = all_segments,
    filter_status = all_statuses
  )
  cat("✔ Single-day date range:", output$filter_count_text, "\n")

  # 7. Empty category selection
  session$setInputs(filter_category = character(0))
  cat("✔ Empty category filter:", output$filter_count_text, "\n")
  stopifnot(output$filter_count_text == "0 / 19,955")

  # 8. Empty region selection
  session$setInputs(filter_category = all_categories, filter_region = character(0))
  cat("✔ Empty region filter:", output$filter_count_text, "\n")
  stopifnot(output$filter_count_text == "0 / 19,955")

  # 9. Empty segment selection
  session$setInputs(filter_region = all_regions, filter_segment = character(0))
  cat("✔ Empty segment filter:", output$filter_count_text, "\n")
  stopifnot(output$filter_count_text == "0 / 19,955")

  # 10. Empty status selection
  session$setInputs(filter_segment = all_segments, filter_status = character(0))
  cat("✔ Empty status filter:", output$filter_count_text, "\n")
  stopifnot(output$filter_count_text == "0 / 19,955")

  # 11. Reset filters
  session$setInputs(btn_reset_filters = 1)
})

cat("\n=======================================================\n")
cat("ALL INTEGRATION AND VALIDATION TESTS PASSED CLEANLY!\n")
cat("=======================================================\n")
