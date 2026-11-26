# R/mod_products.R
# Shiny module for Page 2: Products (Top products, categories, category share, scatter)

mod_products_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    # Row 1: Top 10 Products and Category Bars
    bslib::layout_columns(
      col_widths = c(7, 5),
      class = "mb-4",
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(
          shiny::div(
            class = "d-flex justify-content-between align-items-center",
            shiny::span(class = "fw-bold", "Top 10 Products by Revenue"),
            shiny::span(class = "badge bg-primary", "Bestsellers")
          )
        ),
        bslib::card_body(
          plotly::plotlyOutput(ns("plot_top_products"), height = "380px")
        )
      ),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(
          shiny::div(
            class = "d-flex justify-content-between align-items-center",
            shiny::span(class = "fw-bold", "Revenue by Product Category"),
            shiny::span(class = "badge bg-info", "Categories")
          )
        ),
        bslib::card_body(
          plotly::plotlyOutput(ns("plot_category_bars"), height = "380px")
        )
      )
    ),

    # Row 2: Category Share Donut and Revenue vs Quantity Scatter
    bslib::layout_columns(
      col_widths = c(5, 7),
      class = "mb-4",
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(
          shiny::div(
            class = "d-flex justify-content-between align-items-center",
            shiny::span(class = "fw-bold", "Category Revenue Share"),
            shiny::span(class = "badge bg-secondary", "Distribution")
          )
        ),
        bslib::card_body(
          plotly::plotlyOutput(ns("plot_category_share"), height = "380px")
        )
      ),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(
          shiny::div(
            class = "d-flex justify-content-between align-items-center",
            shiny::span(class = "fw-bold", "Order Revenue vs. Quantity Ordered"),
            shiny::span(class = "badge bg-success", "Scatter Analysis")
          )
        ),
        bslib::card_body(
          plotly::plotlyOutput(ns("plot_scatter"), height = "380px")
        )
      )
    )
  )
}

mod_products_server <- function(id, filtered_data) {
  shiny::moduleServer(id, function(input, output, session) {

    # Top 10 products
    output$plot_top_products <- plotly::renderPlotly({
      df <- filtered_data()
      top_p <- calc_top_products(df, n = 10)
      plot_top_products_bar(top_p)
    })

    # Category bars
    output$plot_category_bars <- plotly::renderPlotly({
      df <- filtered_data()
      cat_df <- calc_category_breakdown(df)
      plot_category_bars(cat_df)
    })

    # Category share donut
    output$plot_category_share <- plotly::renderPlotly({
      df <- filtered_data()
      cat_df <- calc_category_breakdown(df)
      plot_category_share_donut(cat_df)
    })

    # Revenue vs Quantity scatter
    output$plot_scatter <- plotly::renderPlotly({
      df <- filtered_data()
      plot_revenue_vs_quantity(df)
    })
  })
}
