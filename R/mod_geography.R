# R/mod_geography.R
# Shiny module for Page 4: Geography (Revenue by Region and Country)

mod_geography_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    # Row 1: Geographic KPI Highlights
    bslib::layout_column_wrap(
      width = "280px",
      class = "mb-4",
      bslib::value_box(
        title = "Top Region",
        value = shiny::textOutput(ns("kpi_top_region")),
        showcase = bsicons::bs_icon("globe-americas"),
        theme = "primary",
        shiny::tags$p(shiny::textOutput(ns("kpi_top_region_sub")), class = "fs-6 mb-0 text-muted")
      ),
      bslib::value_box(
        title = "Top Country",
        value = shiny::textOutput(ns("kpi_top_country")),
        showcase = bsicons::bs_icon("geo-alt-fill"),
        theme = "teal",
        shiny::tags$p(shiny::textOutput(ns("kpi_top_country_sub")), class = "fs-6 mb-0 text-muted")
      ),
      bslib::value_box(
        title = "Active Markets",
        value = shiny::textOutput(ns("kpi_active_countries")),
        showcase = bsicons::bs_icon("flag-fill"),
        theme = "indigo",
        shiny::tags$p("Countries with sales", class = "fs-6 mb-0 text-muted")
      )
    ),

    # Row 2: Charts
    bslib::layout_columns(
      col_widths = c(6, 6),
      class = "mb-4",
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(
          shiny::div(
            class = "d-flex justify-content-between align-items-center",
            shiny::span(class = "fw-bold", "Revenue by Region"),
            shiny::span(class = "badge bg-primary", "Continental")
          )
        ),
        bslib::card_body(
          plotly::plotlyOutput(ns("plot_region"), height = "420px")
        )
      ),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(
          shiny::div(
            class = "d-flex justify-content-between align-items-center",
            shiny::span(class = "fw-bold", "Revenue by Top Countries"),
            shiny::span(class = "badge bg-info", "Top Markets")
          )
        ),
        bslib::card_body(
          plotly::plotlyOutput(ns("plot_country"), height = "420px")
        )
      )
    )
  )
}

mod_geography_server <- function(id, filtered_data) {
  shiny::moduleServer(id, function(input, output, session) {

    # Top Region KPI
    region_summary <- shiny::reactive({
      calc_geography_summary(filtered_data(), level = "region")
    })

    country_summary <- shiny::reactive({
      calc_geography_summary(filtered_data(), level = "country")
    })

    output$kpi_top_region <- shiny::renderText({
      r_df <- region_summary()
      if (nrow(r_df) == 0) return("N/A")
      r_df$location[1]
    })

    output$kpi_top_region_sub <- shiny::renderText({
      r_df <- region_summary()
      if (nrow(r_df) == 0) return("No data")
      paste0("$", format(round(r_df$revenue[1], 0), big.mark = ","), " (", r_df$share_pct[1], "% share)")
    })

    output$kpi_top_country <- shiny::renderText({
      c_df <- country_summary()
      if (nrow(c_df) == 0) return("N/A")
      c_df$location[1]
    })

    output$kpi_top_country_sub <- shiny::renderText({
      c_df <- country_summary()
      if (nrow(c_df) == 0) return("No data")
      paste0("$", format(round(c_df$revenue[1], 0), big.mark = ","), " (", c_df$share_pct[1], "% share)")
    })

    output$kpi_active_countries <- shiny::renderText({
      c_df <- country_summary()
      format(nrow(c_df), big.mark = ",")
    })

    # Region plot
    output$plot_region <- plotly::renderPlotly({
      plot_geography_bars(region_summary(), title_suffix = "by Region")
    })

    # Country plot
    output$plot_country <- plotly::renderPlotly({
      plot_geography_bars(country_summary(), title_suffix = "by Country")
    })
  })
}
