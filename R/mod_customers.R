# R/mod_customers.R
# Shiny module for Page 3: Customers (Segment breakdown, New vs Returning, Repeat Purchase, RFM)

mod_customers_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    # Row 1: Customer KPI Highlights
    bslib::layout_column_wrap(
      width = "280px",
      class = "mb-4",
      bslib::value_box(
        title = "Repeat Purchase Rate",
        value = shiny::textOutput(ns("kpi_repeat_rate")),
        showcase = bsicons::bs_icon("arrow-repeat"),
        theme = "teal",
        shiny::tags$p("Buyers with > 1 order", class = "fs-6 mb-0 text-muted")
      ),
      bslib::value_box(
        title = "Active Customers",
        value = shiny::textOutput(ns("kpi_cust_count")),
        showcase = bsicons::bs_icon("people-fill"),
        theme = "primary",
        shiny::tags$p("In filtered period", class = "fs-6 mb-0 text-muted")
      ),
      bslib::value_box(
        title = "Top Customer Segment",
        value = shiny::textOutput(ns("kpi_top_segment")),
        showcase = bsicons::bs_icon("award"),
        theme = "indigo",
        shiny::tags$p(shiny::textOutput(ns("kpi_top_segment_sub")), class = "fs-6 mb-0 text-muted")
      )
    ),

    # Row 2: Customer Visualizations
    bslib::layout_columns(
      col_widths = c(7, 5),
      class = "mb-4",
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(
          shiny::div(
            class = "d-flex justify-content-between align-items-center",
            shiny::span(class = "fw-bold", "Customer Segment Revenue & Orders"),
            shiny::span(class = "badge bg-primary", "B2C / B2B")
          )
        ),
        bslib::card_body(
          plotly::plotlyOutput(ns("plot_segments"), height = "360px")
        )
      ),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(
          shiny::div(
            class = "d-flex justify-content-between align-items-center",
            shiny::span(class = "fw-bold", "New vs. Returning Customers"),
            shiny::span(class = "badge bg-success", "Retention")
          )
        ),
        bslib::card_body(
          plotly::plotlyOutput(ns("plot_new_vs_returning"), height = "360px")
        )
      )
    ),

    # Row 3: RFM Summary Table
    bslib::card(
      full_screen = TRUE,
      bslib::card_header(
        shiny::div(
          class = "d-flex justify-content-between align-items-center",
          shiny::span(class = "fw-bold", "RFM Customer Segmentation Summary"),
          shiny::span(class = "badge bg-dark", "RFM Analysis")
        )
      ),
      bslib::card_body(
        shiny::p(
          class = "text-muted small mb-2",
          paste(
            "Customers segmented by Recency (days since last purchase),",
            "Frequency (number of orders), and Monetary value (total spend)."
          )
        ),
        DT::DTOutput(ns("table_rfm"))
      )
    )
  )
}

mod_customers_server <- function(id, filtered_data, full_data) {
  shiny::moduleServer(id, function(input, output, session) {

    # Repeat Purchase Rate KPI
    output$kpi_repeat_rate <- shiny::renderText({
      df <- filtered_data()
      paste0(calc_repeat_purchase_rate(df), "%")
    })

    # Active Customers KPI
    output$kpi_cust_count <- shiny::renderText({
      df <- filtered_data()
      format(calc_unique_customers(df), big.mark = ",")
    })

    # Top Segment KPI
    top_seg_data <- shiny::reactive({
      df <- filtered_data()
      if (is.null(df) || nrow(df) == 0) {
        return(list(name = "N/A", rev = 0))
      }
      agg <- aggregate(revenue ~ customer_segment, data = df, FUN = sum)
      top_row <- agg[which.max(agg$revenue), ]
      list(name = top_row$customer_segment, rev = top_row$revenue)
    })

    output$kpi_top_segment <- shiny::renderText({
      top_seg_data()$name
    })

    output$kpi_top_segment_sub <- shiny::renderText({
      paste0("$", format(round(top_seg_data()$rev, 0), big.mark = ","), " total revenue")
    })

    # Segment plot
    output$plot_segments <- plotly::renderPlotly({
      df <- filtered_data()
      plot_segment_breakdown(df)
    })

    # New vs Returning plot
    output$plot_new_vs_returning <- plotly::renderPlotly({
      df <- filtered_data()
      nvr <- calc_new_vs_returning(df, full_df = full_data())
      plot_new_vs_returning(nvr)
    })

    # RFM Table
    output$table_rfm <- DT::renderDT({
      df <- filtered_data()
      rfm_res <- calc_rfm(df)
      tier_df <- rfm_res$tier_summary

      if (nrow(tier_df) == 0) {
        return(DT::datatable(
          data.frame(Message = "No RFM customer records found for selected filters."),
          options = list(dom = "t"),
          rownames = FALSE
        ))
      }

      # Format table
      DT::datatable(
        tier_df,
        colnames = c("Customer Tier", "Customers", "Total Revenue ($)", "Avg Recency (Days)", "Avg Frequency (Orders)"),
        options = list(
          pageLength = 10,
          dom = "t",
          ordering = TRUE,
          scrollX = TRUE
        ),
        rownames = FALSE
      ) %>%
        DT::formatCurrency("total_revenue", currency = "$", digits = 2) %>%
        DT::formatRound(c("customer_count", "avg_recency", "avg_frequency"), digits = 1)
    })
  })
}
