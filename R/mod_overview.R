# R/mod_overview.R
# Shiny module for Page 1: Overview (KPIs and Monthly Trend)

mod_overview_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    # Row 1: KPI Cards (6 cards in responsive grid)
    bslib::layout_column_wrap(
      width = "250px",
      class = "mb-4",
      bslib::value_box(
        title = "Total Revenue",
        value = shiny::textOutput(ns("kpi_revenue")),
        showcase = bsicons::bs_icon("currency-dollar"),
        theme = "primary",
        shiny::tags$p(shiny::textOutput(ns("kpi_revenue_sub")), class = "fs-6 mb-0 text-muted")
      ),
      bslib::value_box(
        title = "Total Orders",
        value = shiny::textOutput(ns("kpi_orders")),
        showcase = bsicons::bs_icon("cart-check"),
        theme = "teal",
        shiny::tags$p(shiny::textOutput(ns("kpi_orders_sub")), class = "fs-6 mb-0 text-muted")
      ),
      bslib::value_box(
        title = "Average Order Value",
        value = shiny::textOutput(ns("kpi_aov")),
        showcase = bsicons::bs_icon("bag"),
        theme = "indigo",
        shiny::tags$p("Revenue per order", class = "fs-6 mb-0 text-muted")
      ),
      bslib::value_box(
        title = "Unique Customers",
        value = shiny::textOutput(ns("kpi_customers")),
        showcase = bsicons::bs_icon("people"),
        theme = "info",
        shiny::tags$p("Distinct buyers", class = "fs-6 mb-0 text-muted")
      ),
      bslib::value_box(
        title = "Return Rate",
        value = shiny::textOutput(ns("kpi_return_rate")),
        showcase = bsicons::bs_icon("arrow-counterclockwise"),
        theme = "warning",
        shiny::tags$p(shiny::textOutput(ns("kpi_returns_sub")), class = "fs-6 mb-0 text-muted")
      ),
      bslib::value_box(
        title = "Period Growth",
        value = shiny::textOutput(ns("kpi_growth")),
        showcase = bsicons::bs_icon("graph-up-arrow"),
        theme = "success",
        shiny::tags$p(shiny::textOutput(ns("kpi_growth_sub")), class = "fs-6 mb-0 text-muted")
      )
    ),

    # Row 2: Monthly Revenue Trend Chart Card
    bslib::card(
      full_screen = TRUE,
      bslib::card_header(
        shiny::div(
          class = "d-flex justify-content-between align-items-center",
          shiny::span(class = "fw-bold", "Monthly Revenue & Performance Trend"),
          shiny::span(class = "badge bg-light text-dark", "Interactive Plotly")
        )
      ),
      bslib::card_body(
        plotly::plotlyOutput(ns("plot_trend"), height = "400px")
      )
    )
  )
}

mod_overview_server <- function(id, filtered_data, full_data, date_range) {
  shiny::moduleServer(id, function(input, output, session) {

    # KPI 1: Total Revenue
    output$kpi_revenue <- shiny::renderText({
      df <- filtered_data()
      rev_val <- calc_total_revenue(df)
      paste0("$", format(round(rev_val, 2), nsmall = 2, big.mark = ",", scientific = FALSE))
    })

    output$kpi_revenue_sub <- shiny::renderText({
      df <- filtered_data()
      comp_rev <- calc_total_revenue(df, only_completed = TRUE)
      paste0("Completed: $", format(round(comp_rev, 0), big.mark = ","))
    })

    # KPI 2: Total Orders
    output$kpi_orders <- shiny::renderText({
      df <- filtered_data()
      format(calc_total_orders(df), big.mark = ",")
    })

    output$kpi_orders_sub <- shiny::renderText({
      df <- filtered_data()
      n_items <- sum(df$quantity, na.rm = TRUE)
      paste0(format(n_items, big.mark = ","), " items sold")
    })

    # KPI 3: Average Order Value (AOV)
    output$kpi_aov <- shiny::renderText({
      df <- filtered_data()
      paste0("$", format(calc_aov(df), nsmall = 2, big.mark = ","))
    })

    # KPI 4: Unique Customers
    output$kpi_customers <- shiny::renderText({
      df <- filtered_data()
      format(calc_unique_customers(df), big.mark = ",")
    })

    # KPI 5: Return Rate
    output$kpi_return_rate <- shiny::renderText({
      df <- filtered_data()
      paste0(calc_return_rate(df), "%")
    })

    output$kpi_returns_sub <- shiny::renderText({
      df <- filtered_data()
      n_ret <- length(unique(df$order_id[df$order_status == "Returned"]))
      paste0(format(n_ret, big.mark = ","), " returned orders")
    })

    # KPI 6: Period Growth vs Previous Period
    growth_info <- shiny::reactive({
      calc_period_growth(filtered_data(), full_data(), date_range())
    })

    output$kpi_growth <- shiny::renderText({
      g <- growth_info()
      sign_char <- if (g$growth_pct > 0) "+" else ""
      paste0(sign_char, g$growth_pct, "%")
    })

    output$kpi_growth_sub <- shiny::renderText({
      g <- growth_info()
      paste0("Prev period: $", format(round(g$prev_revenue, 0), big.mark = ","))
    })

    # Trend Plot
    output$plot_trend <- plotly::renderPlotly({
      df <- filtered_data()
      trend_df <- calc_sales_trends(df, granularity = "monthly")
      plot_monthly_revenue_trend(trend_df)
    })
  })
}
