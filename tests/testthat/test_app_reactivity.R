# tests/testthat/test_app_reactivity.R
library(shiny)
library(here)

source(here::here("app.R"))

test_that("full Shiny app initializes and responds to reactive filters", {
  testServer(server, {
    # 1. Default state
    expect_equal(output$filter_count_text, "19,955 / 19,955")

    # 2. Filter single category
    session$setInputs(filter_category = "Electronics")
    expect_true(grepl("^6,[0-9]{3} / 19,955$", output$filter_count_text))

    # 3. Empty filter
    session$setInputs(filter_category = character(0))
    expect_equal(output$filter_count_text, "0 / 19,955")

    # 4. Reset filters
    session$setInputs(btn_reset_filters = 1)
  })
})

test_that("mod_overview_server renders KPIs and trend without errors", {
  full_r <- reactive(raw_sales)
  date_r <- reactive(c(min_order_date, max_order_date))

  testServer(
    mod_overview_server,
    args = list(filtered_data = full_r, full_data = full_r, date_range = date_r),
    {
      expect_true(nzchar(output$kpi_revenue))
      expect_true(nzchar(output$kpi_orders))
      expect_true(nzchar(output$kpi_aov))
      expect_true(nzchar(output$kpi_customers))
      expect_true(nzchar(output$kpi_return_rate))
      expect_true(nzchar(output$kpi_growth))
      expect_s3_class(output$plot_trend, "json")
    }
  )
})

test_that("mod_data_server generates valid CSV download", {
  full_r <- reactive(raw_sales)

  testServer(mod_data_server, args = list(filtered_data = full_r), {
    expect_true(grepl("19,955 Records", output$row_count_badge))
    download_file <- output$download_csv
    expect_true(file.exists(download_file))
    csv_data <- read.csv(download_file, stringsAsFactors = FALSE)
    expect_equal(nrow(csv_data), 19955)
  })
})
