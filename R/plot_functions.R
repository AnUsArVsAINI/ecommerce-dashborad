# R/plot_functions.R
# Reusable, robust Plotly visualization functions for the dashboard.
# Every plot handles empty states gracefully with titles, labels, and consistent styling.

# Global theme constants
theme_palette <- c(
  "#2563EB", # Blue
  "#10B981", # Emerald
  "#F59E0B", # Amber
  "#8B5CF6", # Purple
  "#EC4899", # Pink
  "#06B6D4", # Cyan
  "#F97316", # Orange
  "#64748B"  # Slate
)

font_family <- "Inter, -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, sans-serif"

#' Empty State Plot
#'
#' Displays a clean, readable message when filtered data has zero rows.
#'
#' @param message Text string to display in center.
#' @return plotly object.
plot_empty_state <- function(message = "No data available for the selected filters.") {
  plotly::plot_ly(type = "scatter", mode = "markers", visible = FALSE) %>%
    plotly::layout(
      xaxis = list(visible = FALSE, showgrid = FALSE),
      yaxis = list(visible = FALSE, showgrid = FALSE),
      annotations = list(
        list(
          text = paste0("<b>No Data Found</b><br><span style='color:#64748b;font-size:13px;'>", message, "</span>"),
          xref = "paper",
          yref = "paper",
          x = 0.5,
          y = 0.5,
          showarrow = FALSE,
          font = list(family = font_family, size = 16, color = "#1e293b")
        )
      ),
      plot_bgcolor = "#f8fafc",
      paper_bgcolor = "transparent",
      margin = list(l = 20, r = 20, t = 20, b = 20)
    ) %>%
    plotly::config(displayModeBar = FALSE)
}

#' Monthly Revenue Trend Line Plot
#'
#' @param trend_df Data frame from calc_sales_trends(df, "monthly").
#' @return plotly object.
plot_monthly_revenue_trend <- function(trend_df) {
  if (is.null(trend_df) || nrow(trend_df) == 0) {
    return(plot_empty_state("No sales data available for the monthly revenue trend."))
  }

  p <- plotly::plot_ly(
    data = trend_df,
    x = ~period_date,
    y = ~revenue,
    type = "scatter",
    mode = "lines+markers",
    line = list(color = "#2563eb", width = 3, shape = "spline"),
    marker = list(color = "#1d4ed8", size = 7),
    fill = "tozeroy",
    fillcolor = "rgba(37, 99, 235, 0.08)",
    text = ~paste0(
      "<b>Month:</b> ", period, "<br>",
      "<b>Revenue:</b> $", format(round(revenue, 2), big.mark = ","), "<br>",
      "<b>Orders:</b> ", format(orders, big.mark = ","), "<br>",
      "<b>AOV:</b> $", format(round(aov, 2), big.mark = ",")
    ),
    hoverinfo = "text"
  ) %>%
    plotly::layout(
      title = list(
        text = "<b>Monthly Revenue Trend</b>",
        font = list(family = font_family, size = 15, color = "#1e293b"),
        x = 0.05
      ),
      xaxis = list(
        title = list(text = "Date (Month)", font = list(family = font_family, size = 12)),
        tickformat = "%b %Y",
        showgrid = TRUE,
        gridcolor = "#e2e8f0"
      ),
      yaxis = list(
        title = list(text = "Revenue ($)", font = list(family = font_family, size = 12)),
        tickprefix = "$",
        showgrid = TRUE,
        gridcolor = "#e2e8f0"
      ),
      plot_bgcolor = "#ffffff",
      paper_bgcolor = "transparent",
      hovermode = "x unified",
      margin = list(l = 60, r = 30, t = 50, b = 50)
    ) %>%
    plotly::config(displaylogo = FALSE, modeBarButtonsToRemove = c("lasso2d", "select2d"))

  p
}

#' Top 10 Products Horizontal Bar Chart
#'
#' @param top_prods_df Data frame from calc_top_products(df, n = 10).
#' @return plotly object.
plot_top_products_bar <- function(top_prods_df) {
  if (is.null(top_prods_df) || nrow(top_prods_df) == 0) {
    return(plot_empty_state("No product sales found for current filter selection."))
  }

  df_sorted <- top_prods_df[order(top_prods_df$revenue), ]
  df_sorted$product_label <- factor(df_sorted$product_name, levels = df_sorted$product_name)

  p <- plotly::plot_ly(
    data = df_sorted,
    y = ~product_label,
    x = ~revenue,
    type = "bar",
    orientation = "h",
    marker = list(
      color = "#3b82f6",
      line = list(color = "#1d4ed8", width = 1)
    ),
    text = ~paste0("$", format(round(revenue, 0), big.mark = ",")),
    textposition = "outside",
    hoverinfo = "text",
    hovertext = ~paste0(
      "<b>Product:</b> ", product_name, "<br>",
      "<b>Category:</b> ", category, "<br>",
      "<b>Revenue:</b> $", format(round(revenue, 2), big.mark = ","), "<br>",
      "<b>Units Sold:</b> ", format(quantity, big.mark = ",")
    )
  ) %>%
    plotly::layout(
      title = list(
        text = "<b>Top 10 Products by Revenue</b>",
        font = list(family = font_family, size = 15, color = "#1e293b"),
        x = 0.05
      ),
      xaxis = list(
        title = list(text = "Total Revenue ($)", font = list(family = font_family, size = 12)),
        tickprefix = "$",
        showgrid = TRUE,
        gridcolor = "#e2e8f0"
      ),
      yaxis = list(
        title = list(text = "", font = list(family = font_family, size = 12)),
        automargin = TRUE
      ),
      plot_bgcolor = "#ffffff",
      paper_bgcolor = "transparent",
      margin = list(l = 150, r = 50, t = 50, b = 50)
    ) %>%
    plotly::config(displaylogo = FALSE, modeBarButtonsToRemove = c("lasso2d", "select2d"))

  p
}

#' Category Revenue Bar Chart
#'
#' @param cat_df Data frame from calc_category_breakdown(df).
#' @return plotly object.
plot_category_bars <- function(cat_df) {
  if (is.null(cat_df) || nrow(cat_df) == 0) {
    return(plot_empty_state("No category data found."))
  }

  p <- plotly::plot_ly(
    data = cat_df,
    x = ~category,
    y = ~revenue,
    type = "bar",
    color = ~category,
    colors = theme_palette[seq_len(min(length(theme_palette), nrow(cat_df)))],
    text = ~paste0("$", format(round(revenue, 0), big.mark = ",")),
    textposition = "outside",
    hoverinfo = "text",
    hovertext = ~paste0(
      "<b>Category:</b> ", category, "<br>",
      "<b>Revenue:</b> $", format(round(revenue, 2), big.mark = ","), "<br>",
      "<b>Orders:</b> ", format(orders, big.mark = ","), "<br>",
      "<b>Units:</b> ", format(units_sold, big.mark = ","), "<br>",
      "<b>Estimated Profit:</b> $", format(round(profit, 2), big.mark = ",")
    )
  ) %>%
    plotly::layout(
      title = list(
        text = "<b>Revenue by Product Category</b>",
        font = list(family = font_family, size = 15, color = "#1e293b"),
        x = 0.05
      ),
      xaxis = list(
        title = list(text = "Product Category", font = list(family = font_family, size = 12)),
        showgrid = FALSE
      ),
      yaxis = list(
        title = list(text = "Total Revenue ($)", font = list(family = font_family, size = 12)),
        tickprefix = "$",
        showgrid = TRUE,
        gridcolor = "#e2e8f0"
      ),
      showlegend = FALSE,
      plot_bgcolor = "#ffffff",
      paper_bgcolor = "transparent",
      margin = list(l = 60, r = 30, t = 50, b = 50)
    ) %>%
    plotly::config(displaylogo = FALSE)

  p
}

#' Category Share Donut Chart
#'
#' @param cat_df Data frame from calc_category_breakdown(df).
#' @return plotly object.
plot_category_share_donut <- function(cat_df) {
  if (is.null(cat_df) || nrow(cat_df) == 0) {
    return(plot_empty_state("No category breakdown data."))
  }

  p <- plotly::plot_ly(
    data = cat_df,
    labels = ~category,
    values = ~revenue,
    type = "pie",
    hole = 0.55,
    textposition = "inside",
    textinfo = "label+percent",
    marker = list(colors = theme_palette[seq_len(min(length(theme_palette), nrow(cat_df)))]),
    hoverinfo = "text",
    hovertext = ~paste0(
      "<b>", category, "</b><br>",
      "Revenue: $", format(round(revenue, 2), big.mark = ","), "<br>",
      "Share: ", share_pct, "%"
    )
  ) %>%
    plotly::layout(
      title = list(
        text = "<b>Category Revenue Share</b>",
        font = list(family = font_family, size = 15, color = "#1e293b"),
        x = 0.05
      ),
      showlegend = TRUE,
      legend = list(orientation = "h", x = 0.1, y = -0.1),
      paper_bgcolor = "transparent",
      margin = list(l = 30, r = 30, t = 50, b = 50)
    ) %>%
    plotly::config(displaylogo = FALSE)

  p
}

#' Revenue vs Quantity Scatter Plot
#'
#' @param df Filtered sales data frame.
#' @param sample_limit Max rows to plot to maintain snappy performance.
#' @return plotly object.
plot_revenue_vs_quantity <- function(df, sample_limit = 2500) {
  if (is.null(df) || nrow(df) == 0) {
    return(plot_empty_state("No data available for Revenue vs Quantity scatter plot."))
  }

  plot_data <- df
  if (nrow(plot_data) > sample_limit) {
    # Sample down smoothly for fast browser rendering
    set.seed(123)
    plot_data <- plot_data[sample(seq_len(nrow(plot_data)), size = sample_limit), ]
  }

  p <- plotly::plot_ly(
    data = plot_data,
    x = ~quantity,
    y = ~revenue,
    color = ~category,
    colors = theme_palette[seq_along(unique(df$category))],
    type = "scatter",
    mode = "markers",
    marker = list(size = 7, opacity = 0.65),
    hoverinfo = "text",
    hovertext = ~paste0(
      "<b>Product:</b> ", product_name, "<br>",
      "<b>Category:</b> ", category, "<br>",
      "<b>Quantity:</b> ", quantity, "<br>",
      "<b>Revenue:</b> $", format(round(revenue, 2), big.mark = ","), "<br>",
      "<b>Discount:</b> ", round(discount * 100, 0), "%"
    )
  ) %>%
    plotly::layout(
      title = list(
        text = "<b>Order Revenue vs. Quantity Sold</b>",
        font = list(family = font_family, size = 15, color = "#1e293b"),
        x = 0.05
      ),
      xaxis = list(
        title = list(text = "Quantity Ordered", font = list(family = font_family, size = 12)),
        showgrid = TRUE,
        gridcolor = "#e2e8f0"
      ),
      yaxis = list(
        title = list(text = "Order Revenue ($)", font = list(family = font_family, size = 12)),
        tickprefix = "$",
        showgrid = TRUE,
        gridcolor = "#e2e8f0"
      ),
      legend = list(orientation = "h", x = 0.05, y = -0.2),
      plot_bgcolor = "#ffffff",
      paper_bgcolor = "transparent",
      margin = list(l = 60, r = 30, t = 50, b = 60)
    ) %>%
    plotly::config(displaylogo = FALSE, modeBarButtonsToRemove = c("lasso2d", "select2d"))

  p
}

#' Customer Segment Breakdown Bar Chart
#'
#' @param df Filtered sales data frame.
#' @return plotly object.
plot_segment_breakdown <- function(df) {
  if (is.null(df) || nrow(df) == 0 || !"customer_segment" %in% names(df)) {
    return(plot_empty_state("No customer segment data available."))
  }

  segs <- unique(df$customer_segment)
  seg_df <- do.call(rbind, lapply(segs, function(s) {
    sub_df <- df[df$customer_segment == s, ]
    data.frame(
      segment = s,
      revenue = sum(sub_df$revenue, na.rm = TRUE),
      orders = length(unique(sub_df$order_id)),
      customers = length(unique(sub_df$customer_id)),
      stringsAsFactors = FALSE
    )
  }))
  seg_df <- seg_df[order(-seg_df$revenue), ]

  p <- plotly::plot_ly(
    data = seg_df,
    x = ~segment,
    y = ~revenue,
    type = "bar",
    marker = list(color = "#4f46e5"),
    text = ~paste0("$", format(round(revenue, 0), big.mark = ",")),
    textposition = "outside",
    hoverinfo = "text",
    hovertext = ~paste0(
      "<b>Segment:</b> ", segment, "<br>",
      "<b>Revenue:</b> $", format(round(revenue, 2), big.mark = ","), "<br>",
      "<b>Orders:</b> ", format(orders, big.mark = ","), "<br>",
      "<b>Customers:</b> ", format(customers, big.mark = ",")
    )
  ) %>%
    plotly::layout(
      title = list(
        text = "<b>Sales Revenue by Customer Segment</b>",
        font = list(family = font_family, size = 15, color = "#1e293b"),
        x = 0.05
      ),
      xaxis = list(
        title = list(text = "Customer Segment", font = list(family = font_family, size = 12)),
        showgrid = FALSE
      ),
      yaxis = list(
        title = list(text = "Revenue ($)", font = list(family = font_family, size = 12)),
        tickprefix = "$",
        showgrid = TRUE,
        gridcolor = "#e2e8f0"
      ),
      plot_bgcolor = "#ffffff",
      paper_bgcolor = "transparent",
      margin = list(l = 60, r = 30, t = 50, b = 50)
    ) %>%
    plotly::config(displaylogo = FALSE)

  p
}

#' New vs Returning Customers Donut Chart
#'
#' @param nvr_df Data frame from calc_new_vs_returning(df).
#' @return plotly object.
plot_new_vs_returning <- function(nvr_df) {
  if (is.null(nvr_df) || nrow(nvr_df) == 0 || sum(nvr_df$revenue) == 0) {
    return(plot_empty_state("No data for New vs Returning customers."))
  }

  p <- plotly::plot_ly(
    data = nvr_df,
    labels = ~customer_type,
    values = ~revenue,
    type = "pie",
    hole = 0.55,
    textposition = "inside",
    textinfo = "label+percent",
    marker = list(colors = c("#10b981", "#3b82f6")),
    hoverinfo = "text",
    hovertext = ~paste0(
      "<b>", customer_type, "</b><br>",
      "Revenue: $", format(round(revenue, 2), big.mark = ","), "<br>",
      "Orders: ", format(orders, big.mark = ","), "<br>",
      "Customers: ", format(customers, big.mark = ",")
    )
  ) %>%
    plotly::layout(
      title = list(
        text = "<b>New vs. Returning Customer Revenue</b>",
        font = list(family = font_family, size = 15, color = "#1e293b"),
        x = 0.05
      ),
      legend = list(orientation = "h", x = 0.1, y = -0.1),
      paper_bgcolor = "transparent",
      margin = list(l = 30, r = 30, t = 50, b = 50)
    ) %>%
    plotly::config(displaylogo = FALSE)

  p
}

#' Geographic Revenue Bar Chart (Region or Country)
#'
#' @param geo_df Data frame from calc_geography_summary(df, level).
#' @param title_suffix Character suffix (e.g. 'by Region' or 'by Country').
#' @return plotly object.
plot_geography_bars <- function(geo_df, title_suffix = "by Region") {
  if (is.null(geo_df) || nrow(geo_df) == 0) {
    return(plot_empty_state(paste0("No geographic sales data available ", title_suffix, ".")))
  }

  # Sort ascending for horizontal bar chart
  geo_sorted <- geo_df[order(geo_df$revenue), ]
  if (nrow(geo_sorted) > 15) {
    geo_sorted <- geo_sorted[(nrow(geo_sorted) - 14):nrow(geo_sorted), ]
  }
  geo_sorted$loc_factor <- factor(geo_sorted$location, levels = geo_sorted$location)

  p <- plotly::plot_ly(
    data = geo_sorted,
    y = ~loc_factor,
    x = ~revenue,
    type = "bar",
    orientation = "h",
    marker = list(
      color = "#0284c7",
      line = list(color = "#0369a1", width = 1)
    ),
    text = ~paste0("$", format(round(revenue, 0), big.mark = ",")),
    textposition = "outside",
    hoverinfo = "text",
    hovertext = ~paste0(
      "<b>Location:</b> ", location, "<br>",
      "<b>Revenue:</b> $", format(round(revenue, 2), big.mark = ","), "<br>",
      "<b>Orders:</b> ", format(orders, big.mark = ","), "<br>",
      "<b>Customers:</b> ", format(customers, big.mark = ",")
    )
  ) %>%
    plotly::layout(
      title = list(
        text = paste0("<b>Revenue ", title_suffix, "</b>"),
        font = list(family = font_family, size = 15, color = "#1e293b"),
        x = 0.05
      ),
      xaxis = list(
        title = list(text = "Total Revenue ($)", font = list(family = font_family, size = 12)),
        tickprefix = "$",
        showgrid = TRUE,
        gridcolor = "#e2e8f0"
      ),
      yaxis = list(
        title = list(text = "", font = list(family = font_family, size = 12)),
        automargin = TRUE
      ),
      plot_bgcolor = "#ffffff",
      paper_bgcolor = "transparent",
      margin = list(l = 120, r = 50, t = 50, b = 50)
    ) %>%
    plotly::config(displaylogo = FALSE)

  p
}

#' Dynamic Sales Trend Plot
#'
#' @param trend_df Data frame from calc_sales_trends(df, granularity).
#' @param granularity Character ('monthly', 'weekly', 'daily').
#' @return plotly object.
plot_sales_trend_flexible <- function(trend_df, granularity = "monthly") {
  if (is.null(trend_df) || nrow(trend_df) == 0) {
    return(plot_empty_state("No trend data available for current date range."))
  }

  gran_title <- switch(granularity,
    "monthly" = "Monthly",
    "weekly" = "Weekly",
    "daily" = "Daily",
    "Sales"
  )

  p <- plotly::plot_ly(
    data = trend_df,
    x = ~period_date,
    y = ~revenue,
    type = "scatter",
    mode = "lines+markers",
    line = list(color = "#0ea5e9", width = 2.5),
    marker = list(color = "#0284c7", size = 5),
    fill = "tozeroy",
    fillcolor = "rgba(14, 165, 233, 0.08)",
    text = ~paste0(
      "<b>Period:</b> ", period, "<br>",
      "<b>Revenue:</b> $", format(round(revenue, 2), big.mark = ","), "<br>",
      "<b>Orders:</b> ", format(orders, big.mark = ","), "<br>",
      "<b>AOV:</b> $", format(round(aov, 2), big.mark = ",")
    ),
    hoverinfo = "text"
  ) %>%
    plotly::layout(
      title = list(
        text = paste0("<b>", gran_title, " Revenue Trend</b>"),
        font = list(family = font_family, size = 15, color = "#1e293b"),
        x = 0.05
      ),
      xaxis = list(
        title = list(text = "Date", font = list(family = font_family, size = 12)),
        showgrid = TRUE,
        gridcolor = "#e2e8f0"
      ),
      yaxis = list(
        title = list(text = "Revenue ($)", font = list(family = font_family, size = 12)),
        tickprefix = "$",
        showgrid = TRUE,
        gridcolor = "#e2e8f0"
      ),
      plot_bgcolor = "#ffffff",
      paper_bgcolor = "transparent",
      hovermode = "x unified",
      margin = list(l = 60, r = 30, t = 50, b = 50)
    ) %>%
    plotly::config(displaylogo = FALSE)

  p
}

#' Seasonality Heatmap (Weekday x Month)
#'
#' @param df Filtered sales data frame with 'weekday', 'order_date', 'revenue'.
#' @return plotly object.
plot_seasonality_heatmap <- function(df) {
  if (is.null(df) || nrow(df) == 0 || !"order_date" %in% names(df)) {
    return(plot_empty_state("No data available for seasonality heatmap."))
  }

  days_order <- c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday")
  months_order <- c("Jan", "Feb", "Mar", "Apr", "May", "Jun",
                    "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")

  df$wday <- weekdays(df$order_date)
  df$m_name <- format(df$order_date, "%b")

  # Create full grid
  grid <- expand.grid(wday = days_order, m_name = months_order, stringsAsFactors = FALSE)

  agg <- aggregate(revenue ~ wday + m_name, data = df, FUN = sum)
  merged <- merge(grid, agg, by = c("wday", "m_name"), all.x = TRUE)
  merged$revenue[is.na(merged$revenue)] <- 0

  # Build matrix for heatmap (rows = weekdays, cols = months)
  z_matrix <- matrix(
    0,
    nrow = length(days_order),
    ncol = length(months_order),
    dimnames = list(days_order, months_order)
  )

  for (i in seq_len(nrow(merged))) {
    w <- merged$wday[i]
    m <- merged$m_name[i]
    z_matrix[w, m] <- round(merged$revenue[i], 0)
  }

  p <- plotly::plot_ly(
    x = months_order,
    y = days_order,
    z = z_matrix,
    type = "heatmap",
    colorscale = "Blues",
    reversescale = FALSE,
    hoverinfo = "text",
    text = matrix(
      paste0(
        "<b>Day:</b> ", rep(days_order, length(months_order)), "<br>",
        "<b>Month:</b> ", rep(months_order, each = length(days_order)), "<br>",
        "<b>Revenue:</b> $", format(as.vector(z_matrix), big.mark = ",")
      ),
      nrow = length(days_order),
      ncol = length(months_order)
    )
  ) %>%
    plotly::layout(
      title = list(
        text = "<b>Seasonality Heatmap: Revenue by Day of Week & Month</b>",
        font = list(family = font_family, size = 15, color = "#1e293b"),
        x = 0.05
      ),
      xaxis = list(
        title = list(text = "Month", font = list(family = font_family, size = 12)),
        categoryorder = "array",
        categoryarray = months_order
      ),
      yaxis = list(
        title = list(text = "Day of Week", font = list(family = font_family, size = 12)),
        categoryorder = "array",
        categoryarray = rev(days_order)
      ),
      plot_bgcolor = "#ffffff",
      paper_bgcolor = "transparent",
      margin = list(l = 80, r = 40, t = 50, b = 50)
    ) %>%
    plotly::config(displaylogo = FALSE)

  p
}

#' Year-over-Year Comparison Bar / Line Chart
#'
#' @param yoy_df Data frame from calc_yoy_comparison(df).
#' @return plotly object.
plot_yoy_comparison <- function(yoy_df) {
  if (is.null(yoy_df) || nrow(yoy_df) == 0 || sum(yoy_df$revenue) == 0) {
    return(plot_empty_state("No data available for Year-over-Year comparison."))
  }

  years <- sort(unique(yoy_df$year))
  yoy_df$year_factor <- as.factor(yoy_df$year)

  p <- plotly::plot_ly(
    data = yoy_df,
    x = ~month_name,
    y = ~revenue,
    color = ~year_factor,
    colors = c("#2563eb", "#10b981", "#f59e0b", "#8b5cf6")[seq_along(years)],
    type = "bar",
    hoverinfo = "text",
    hovertext = ~paste0(
      "<b>Year:</b> ", year, "<br>",
      "<b>Month:</b> ", month_name, "<br>",
      "<b>Revenue:</b> $", format(round(revenue, 2), big.mark = ","), "<br>",
      "<b>Orders:</b> ", format(orders, big.mark = ",")
    )
  ) %>%
    plotly::layout(
      barmode = "group",
      title = list(
        text = "<b>Year-over-Year Monthly Revenue Comparison</b>",
        font = list(family = font_family, size = 15, color = "#1e293b"),
        x = 0.05
      ),
      xaxis = list(
        title = list(text = "Month", font = list(family = font_family, size = 12)),
        showgrid = FALSE
      ),
      yaxis = list(
        title = list(text = "Total Revenue ($)", font = list(family = font_family, size = 12)),
        tickprefix = "$",
        showgrid = TRUE,
        gridcolor = "#e2e8f0"
      ),
      legend = list(title = list(text = "<b>Year</b>"), orientation = "h", x = 0.1, y = 1.1),
      plot_bgcolor = "#ffffff",
      paper_bgcolor = "transparent",
      margin = list(l = 60, r = 30, t = 60, b = 50)
    ) %>%
    plotly::config(displaylogo = FALSE)

  p
}
