# app.R
# E-commerce Sales Performance Dashboard
# Production-ready Shiny application using bslib and modular components.

library(shiny)
library(bslib)
library(bsicons)
library(plotly)
library(DT)
library(here)

# Source supporting R scripts and modules
source(here::here("R", "generate_synthetic_data.R"))
source(here::here("R", "data_prep.R"))
source(here::here("R", "kpi_functions.R"))
source(here::here("R", "plot_functions.R"))
source(here::here("R", "mod_overview.R"))
source(here::here("R", "mod_products.R"))
source(here::here("R", "mod_customers.R"))
source(here::here("R", "mod_geography.R"))
source(here::here("R", "mod_trends.R"))
source(here::here("R", "mod_data.R"))

# Initial data loading and cleaning
raw_sales <- load_and_clean_data(here::here("data", "ecommerce_sales.csv"))

min_order_date <- min(raw_sales$order_date, na.rm = TRUE)
max_order_date <- max(raw_sales$order_date, na.rm = TRUE)
all_categories <- sort(unique(raw_sales$category))
all_regions <- sort(unique(raw_sales$region))
all_segments <- sort(unique(raw_sales$customer_segment))
all_statuses <- c("Completed", "Returned", "Cancelled")

# Define modern bslib UI theme
app_theme <- bslib::bs_theme(
  version = 5,
  bootswatch = "zephyr",
  primary = "#2563EB",
  secondary = "#64748B",
  success = "#10B981",
  info = "#06B6D4",
  warning = "#F59E0B",
  danger = "#EF4444",
  base_font = bslib::font_google("Inter"),
  heading_font = bslib::font_google("Inter")
)

ui <- bslib::page_navbar(
  theme = app_theme,
  title = shiny::div(
    class = "d-flex align-items-center gap-2",
    bsicons::bs_icon("graph-up", size = "1.5rem", class = "text-primary"),
    shiny::span(class = "fw-bold", "E-Commerce Analytics")
  ),
  id = "nav_tabs",
  fillable = FALSE,

  # Global Sidebar with all required reactive filters
  sidebar = bslib::sidebar(
    title = shiny::div(
      class = "fw-bold text-uppercase fs-6 text-muted mb-2",
      bsicons::bs_icon("funnel-fill", class = "me-1"),
      "Filters"
    ),
    width = 300,
    open = "always",

    # Filter status badge
    shiny::div(
      class = "mb-3 p-2 bg-light rounded text-center border",
      shiny::tags$small(class = "text-muted", "Active Records:"),
      shiny::div(class = "fw-bold text-primary fs-5", shiny::textOutput("filter_count_text", inline = TRUE))
    ),

    # 1. Date Range Filter
    shiny::dateRangeInput(
      inputId = "filter_dates",
      label = "Order Date Range:",
      start = min_order_date,
      end = max_order_date,
      min = min_order_date,
      max = max_order_date,
      format = "yyyy-mm-dd",
      separator = " to "
    ),

    # 2. Product Category Filter
    shiny::selectizeInput(
      inputId = "filter_category",
      label = "Product Category:",
      choices = all_categories,
      selected = all_categories,
      multiple = TRUE,
      options = list(plugins = list("remove_button"), placeholder = "Select categories...")
    ),

    # 3. Geographic Region Filter
    shiny::selectizeInput(
      inputId = "filter_region",
      label = "Sales Region:",
      choices = all_regions,
      selected = all_regions,
      multiple = TRUE,
      options = list(plugins = list("remove_button"), placeholder = "Select regions...")
    ),

    # 4. Customer Segment Filter
    shiny::selectizeInput(
      inputId = "filter_segment",
      label = "Customer Segment:",
      choices = all_segments,
      selected = all_segments,
      multiple = TRUE,
      options = list(plugins = list("remove_button"), placeholder = "Select segments...")
    ),

    # 5. Order Status Filter
    shiny::checkboxGroupInput(
      inputId = "filter_status",
      label = "Order Status:",
      choices = all_statuses,
      selected = all_statuses
    ),

    # Reset Filters Button
    shiny::actionButton(
      inputId = "btn_reset_filters",
      label = "Reset All Filters",
      icon = bsicons::bs_icon("arrow-counterclockwise"),
      class = "btn-outline-secondary w-100 mt-2"
    )
  ),

  # Page 1: Overview
  bslib::nav_panel(
    title = "Overview",
    icon = bsicons::bs_icon("speedometer2"),
    mod_overview_ui("overview")
  ),

  # Page 2: Products
  bslib::nav_panel(
    title = "Products",
    icon = bsicons::bs_icon("box-seam"),
    mod_products_ui("products")
  ),

  # Page 3: Customers
  bslib::nav_panel(
    title = "Customers",
    icon = bsicons::bs_icon("people"),
    mod_customers_ui("customers")
  ),

  # Page 4: Geography
  bslib::nav_panel(
    title = "Geography",
    icon = bsicons::bs_icon("globe-americas"),
    mod_geography_ui("geography")
  ),

  # Page 5: Trends
  bslib::nav_panel(
    title = "Trends",
    icon = bsicons::bs_icon("graph-up-arrow"),
    mod_trends_ui("trends")
  ),

  # Page 6: Data View & Export
  bslib::nav_panel(
    title = "Data Explorer",
    icon = bsicons::bs_icon("table"),
    mod_data_ui("data_view")
  )
)

server <- function(input, output, session) {

  # Master full dataset stored as reactive value
  full_data_r <- shiny::reactive({
    raw_sales
  })

  # Reset Filters Observer
  shiny::observeEvent(input$btn_reset_filters, {
    shiny::updateDateRangeInput(
      session,
      inputId = "filter_dates",
      start = min_order_date,
      end = max_order_date
    )
    shiny::updateSelectizeInput(
      session,
      inputId = "filter_category",
      selected = all_categories
    )
    shiny::updateSelectizeInput(
      session,
      inputId = "filter_region",
      selected = all_regions
    )
    shiny::updateSelectizeInput(
      session,
      inputId = "filter_segment",
      selected = all_segments
    )
    shiny::updateCheckboxGroupInput(
      session,
      inputId = "filter_status",
      selected = all_statuses
    )
  })

  # Core Reactive Filter: updates every page reactively
  filtered_data_r <- shiny::reactive({
    df <- raw_sales

    # 1. Date Range
    req_dates <- input$filter_dates
    if (is.null(req_dates)) {
      req_dates <- c(min_order_date, max_order_date)
    }
    if (length(req_dates) == 2 && !any(is.na(req_dates))) {
      df <- df[df$order_date >= req_dates[1] & df$order_date <= req_dates[2], , drop = FALSE]
    }

    # 2. Categories
    sel_cats <- if (is.null(input$filter_category)) all_categories else input$filter_category
    df <- df[df$category %in% sel_cats, , drop = FALSE]

    # 3. Regions
    sel_regions <- if (is.null(input$filter_region)) all_regions else input$filter_region
    df <- df[df$region %in% sel_regions, , drop = FALSE]

    # 4. Customer Segments
    sel_segs <- if (is.null(input$filter_segment)) all_segments else input$filter_segment
    df <- df[df$customer_segment %in% sel_segs, , drop = FALSE]

    # 5. Order Status
    sel_status <- if (is.null(input$filter_status)) all_statuses else input$filter_status
    df <- df[df$order_status %in% sel_status, , drop = FALSE]

    df
  })

  # Sidebar record count badge
  output$filter_count_text <- shiny::renderText({
    n_curr <- nrow(filtered_data_r())
    n_tot <- nrow(raw_sales)
    paste0(format(n_curr, big.mark = ","), " / ", format(n_tot, big.mark = ","))
  })

  # Current date range reactive vector for growth calculations
  current_date_range <- shiny::reactive({
    input$filter_dates
  })

  # Invoke module servers
  mod_overview_server("overview", filtered_data_r, full_data_r, current_date_range)
  mod_products_server("products", filtered_data_r)
  mod_customers_server("customers", filtered_data_r, full_data_r)
  mod_geography_server("geography", filtered_data_r)
  mod_trends_server("trends", filtered_data_r)
  mod_data_server("data_view", filtered_data_r)
}

shinyApp(ui = ui, server = server)
