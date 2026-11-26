# R/mod_trends.R
# Shiny module for Page 5: Trends (Daily/Weekly/Monthly toggle, Seasonality heatmap, YoY comparison)

mod_trends_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    # Row 1: Trend with Granularity Toggle
    bslib::card(
      full_screen = TRUE,
      class = "mb-4",
      bslib::card_header(
        shiny::div(
          class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
          shiny::span(class = "fw-bold fs-5", "Sales Revenue Trend Over Time"),
          shiny::radioButtons(
            inputId = ns("granularity"),
            label = NULL,
            choices = c("Monthly" = "monthly", "Weekly" = "weekly", "Daily" = "daily"),
            selected = "monthly",
            inline = TRUE
          )
        )
      ),
      bslib::card_body(
        plotly::plotlyOutput(ns("plot_flexible_trend"), height = "380px")
      )
    ),

    # Row 2: Seasonality Heatmap and YoY Comparison
    bslib::layout_columns(
      col_widths = c(6, 6),
      class = "mb-4",
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(
          shiny::div(
            class = "d-flex justify-content-between align-items-center",
            shiny::span(class = "fw-bold", "Seasonality Heatmap"),
            shiny::span(class = "badge bg-primary", "Weekday x Month")
          )
        ),
        bslib::card_body(
          plotly::plotlyOutput(ns("plot_heatmap"), height = "400px")
        )
      ),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(
          shiny::div(
            class = "d-flex justify-content-between align-items-center",
            shiny::span(class = "fw-bold", "Year-over-Year Comparison"),
            shiny::span(class = "badge bg-success", "YoY Monthly")
          )
        ),
        bslib::card_body(
          plotly::plotlyOutput(ns("plot_yoy"), height = "400px")
        )
      )
    )
  )
}

mod_trends_server <- function(id, filtered_data) {
  shiny::moduleServer(id, function(input, output, session) {

    # Dynamic trend plot
    output$plot_flexible_trend <- plotly::renderPlotly({
      df <- filtered_data()
      gran <- input$granularity
      if (is.null(gran) || !gran %in% c("monthly", "weekly", "daily")) {
        gran <- "monthly"
      }
      trend_df <- calc_sales_trends(df, granularity = gran)
      plot_sales_trend_flexible(trend_df, granularity = gran)
    })

    # Seasonality heatmap
    output$plot_heatmap <- plotly::renderPlotly({
      df <- filtered_data()
      plot_seasonality_heatmap(df)
    })

    # YoY Comparison
    output$plot_yoy <- plotly::renderPlotly({
      df <- filtered_data()
      yoy_df <- calc_yoy_comparison(df)
      plot_yoy_comparison(yoy_df)
    })
  })
}
