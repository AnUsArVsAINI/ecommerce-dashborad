# R/mod_data.R
# Shiny module for Page 6: Raw / Filtered Data View & CSV Download

mod_data_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    bslib::card(
      full_screen = TRUE,
      bslib::card_header(
        shiny::div(
          class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
          shiny::div(
            shiny::span(class = "fw-bold fs-5", "Filtered Sales Transactions"),
            shiny::span(class = "ms-2 badge bg-primary", shiny::textOutput(ns("row_count_badge"), inline = TRUE))
          ),
          shiny::downloadButton(
            outputId = ns("download_csv"),
            label = "Download Filtered CSV",
            class = "btn-outline-primary btn-sm"
          )
        )
      ),
      bslib::card_body(
        DT::DTOutput(ns("sales_table"))
      )
    )
  )
}

mod_data_server <- function(id, filtered_data) {
  shiny::moduleServer(id, function(input, output, session) {

    output$row_count_badge <- shiny::renderText({
      df <- filtered_data()
      paste0(format(nrow(df), big.mark = ","), " Records")
    })

    # Render interactive data table
    output$sales_table <- DT::renderDT({
      df <- filtered_data()

      if (is.null(df) || nrow(df) == 0) {
        return(DT::datatable(
          data.frame(Message = "No orders found matching the filter criteria."),
          options = list(dom = "t"),
          rownames = FALSE
        ))
      }

      display_cols <- c(
        "order_id", "order_date", "customer_id", "customer_segment",
        "product_name", "category", "region", "country",
        "quantity", "unit_price", "discount", "revenue",
        "profit_estimate", "order_status"
      )
      valid_cols <- intersect(display_cols, names(df))
      sub_df <- df[, valid_cols]

      DT::datatable(
        sub_df,
        colnames = c(
          "Order ID", "Date", "Customer", "Segment",
          "Product", "Category", "Region", "Country",
          "Qty", "Unit Price", "Discount", "Revenue",
          "Profit Est.", "Status"
        )[seq_along(valid_cols)],
        filter = "top",
        selection = "none",
        rownames = FALSE,
        options = list(
          pageLength = 15,
          lengthMenu = c(10, 15, 25, 50, 100),
          scrollX = TRUE,
          dom = "lfrtip",
          order = list(list(1, "desc"))
        )
      ) %>%
        DT::formatCurrency(c("unit_price", "revenue", "profit_estimate"), currency = "$", digits = 2) %>%
        DT::formatPercentage("discount", digits = 0) %>%
        DT::formatDate("order_date", method = "toLocaleDateString")
    })

    # CSV Download Handler
    output$download_csv <- shiny::downloadHandler(
      filename = function() {
        paste0("ecommerce_sales_export_", format(Sys.Date(), "%Y%m%d"), ".csv")
      },
      content = function(file) {
        df <- filtered_data()
        write.csv(df, file, row.names = FALSE)
      }
    )
  })
}
