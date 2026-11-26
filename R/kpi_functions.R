# R/kpi_functions.R
# Pure calculation functions for E-commerce KPIs, RFM, and segment metrics.

#' Calculate Total Revenue
#'
#' @param df Data frame with at least 'revenue' and optionally 'order_status'.
#' @param only_completed Logical; if TRUE and "Completed" is present, sum only completed orders.
#' @return Numeric total revenue rounded to 2 decimal places.
calc_total_revenue <- function(df, only_completed = FALSE) {
  if (is.null(df) || nrow(df) == 0 || !"revenue" %in% names(df)) {
    return(0.0)
  }

  if (only_completed && "order_status" %in% names(df) && any(df$order_status == "Completed")) {
    rev_vec <- df$revenue[df$order_status == "Completed"]
  } else {
    rev_vec <- df$revenue
  }

  val <- sum(rev_vec, na.rm = TRUE)
  round(val, 2)
}

#' Calculate Total Orders
#'
#' @param df Data frame with 'order_id'.
#' @return Integer count of unique orders.
calc_total_orders <- function(df) {
  if (is.null(df) || nrow(df) == 0) {
    return(0L)
  }
  if ("order_id" %in% names(df)) {
    return(length(unique(df$order_id[!is.na(df$order_id)])))
  }
  as.integer(nrow(df))
}

#' Calculate Average Order Value (AOV)
#'
#' @param df Data frame with 'revenue' and 'order_id'.
#' @return Numeric AOV rounded to 2 decimal places.
calc_aov <- function(df) {
  if (is.null(df) || nrow(df) == 0) {
    return(0.0)
  }
  tot_rev <- calc_total_revenue(df)
  tot_orders <- calc_total_orders(df)
  if (tot_orders == 0) {
    return(0.0)
  }
  round(tot_rev / tot_orders, 2)
}

#' Calculate Unique Customers Count
#'
#' @param df Data frame with 'customer_id'.
#' @return Integer count of unique customers.
calc_unique_customers <- function(df) {
  if (is.null(df) || nrow(df) == 0 || !"customer_id" %in% names(df)) {
    return(0L)
  }
  length(unique(df$customer_id[!is.na(df$customer_id)]))
}

#' Calculate Return Rate Percentage
#'
#' Return rate = (Returned orders / Total orders) * 100
#'
#' @param df Data frame with 'order_status'.
#' @return Numeric percentage between 0 and 100 rounded to 1 decimal place.
calc_return_rate <- function(df) {
  if (is.null(df) || nrow(df) == 0 || !"order_status" %in% names(df)) {
    return(0.0)
  }
  total_orders <- calc_total_orders(df)
  if (total_orders == 0) {
    return(0.0)
  }

  if ("order_id" %in% names(df)) {
    returned_orders <- length(unique(df$order_id[df$order_status == "Returned"]))
  } else {
    returned_orders <- sum(df$order_status == "Returned", na.rm = TRUE)
  }

  round((returned_orders / total_orders) * 100, 1)
}

#' Calculate Period-over-Period Growth
#'
#' Computes percentage growth comparing current period revenue against
#' the immediately preceding period of the same length.
#'
#' @param current_df Data frame of current filtered period.
#' @param full_df Full data frame containing historical data.
#' @param date_range Optional vector of length 2 (start_date, end_date).
#' @return List with current_rev, prev_rev, and growth_pct (numeric).
calc_period_growth <- function(current_df, full_df = NULL, date_range = NULL) {
  if (is.null(current_df) || nrow(current_df) == 0) {
    return(list(current_revenue = 0, prev_revenue = 0, growth_pct = 0.0))
  }

  current_rev <- calc_total_revenue(current_df)

  if (is.null(date_range) || length(date_range) < 2 || is.null(full_df) || nrow(full_df) == 0) {
    return(list(current_revenue = current_rev, prev_revenue = 0, growth_pct = 0.0))
  }

  start_d <- as.Date(date_range[1])
  end_d <- as.Date(date_range[2])
  duration <- as.integer(end_d - start_d) + 1L

  prev_end <- start_d - 1L
  prev_start <- prev_end - duration + 1L

  # Filter full_df for previous window
  prev_mask <- full_df$order_date >= prev_start & full_df$order_date <= prev_end
  prev_df <- full_df[prev_mask, , drop = FALSE]
  prev_rev <- calc_total_revenue(prev_df)

  if (prev_rev == 0) {
    growth_pct <- if (current_rev > 0) 100.0 else 0.0
  } else {
    growth_pct <- round(((current_rev - prev_rev) / prev_rev) * 100, 1)
  }

  list(
    current_revenue = current_rev,
    prev_revenue = prev_rev,
    growth_pct = growth_pct
  )
}

#' Calculate Repeat Purchase Rate
#'
#' Percentage of unique customers who placed more than 1 order.
#'
#' @param df Data frame with 'customer_id' and 'order_id'.
#' @return Numeric percentage (0 to 100).
calc_repeat_purchase_rate <- function(df) {
  if (is.null(df) || nrow(df) == 0 || !"customer_id" %in% names(df)) {
    return(0.0)
  }

  # Unique customer-order combinations
  cust_orders <- unique(df[, c("customer_id", "order_id")])
  counts <- table(cust_orders$customer_id)

  total_custs <- length(counts)
  if (total_custs == 0) {
    return(0.0)
  }

  repeat_custs <- sum(counts > 1)
  round((repeat_custs / total_custs) * 100, 1)
}

#' Calculate New vs Returning Customers Breakdown
#'
#' Determines customer status based on first historical purchase date.
#'
#' @param df Current filtered dataset.
#' @param full_df Full historical dataset.
#' @return Data frame with status, customers, orders, revenue, and share.
calc_new_vs_returning <- function(df, full_df = NULL) {
  empty_res <- data.frame(
    customer_type = c("New Customers", "Returning Customers"),
    customers = c(0L, 0L),
    orders = c(0L, 0L),
    revenue = c(0.0, 0.0),
    revenue_share = c(0.0, 0.0),
    stringsAsFactors = FALSE
  )

  if (is.null(df) || nrow(df) == 0) {
    return(empty_res)
  }

  ref_data <- if (!is.null(full_df) && nrow(full_df) > 0) full_df else df

  # First order date per customer in reference data
  first_orders <- aggregate(order_date ~ customer_id, data = ref_data, FUN = min)
  names(first_orders)[2] <- "first_order_date"

  merged <- merge(df, first_orders, by = "customer_id", all.x = TRUE)

  min_date <- min(df$order_date, na.rm = TRUE)
  merged$is_new <- merged$first_order_date >= min_date

  new_df <- merged[merged$is_new, , drop = FALSE]
  ret_df <- merged[!merged$is_new, , drop = FALSE]

  new_cust <- length(unique(new_df$customer_id))
  ret_cust <- length(unique(ret_df$customer_id))

  new_ord <- length(unique(new_df$order_id))
  ret_ord <- length(unique(ret_df$order_id))

  new_rev <- sum(new_df$revenue, na.rm = TRUE)
  ret_rev <- sum(ret_df$revenue, na.rm = TRUE)
  tot_rev <- new_rev + ret_rev

  new_share <- if (tot_rev > 0) round((new_rev / tot_rev) * 100, 1) else 0.0
  ret_share <- if (tot_rev > 0) round((ret_rev / tot_rev) * 100, 1) else 0.0

  data.frame(
    customer_type = c("New Customers", "Returning Customers"),
    customers = c(new_cust, ret_cust),
    orders = c(new_ord, ret_ord),
    revenue = round(c(new_rev, ret_rev), 2),
    revenue_share = c(new_share, ret_share),
    stringsAsFactors = FALSE
  )
}

#' Calculate RFM (Recency, Frequency, Monetary) Summary
#'
#' Computes RFM metrics per customer and groups them into actionable tiers.
#'
#' @param df Data frame with 'customer_id', 'order_date', 'revenue', 'order_id'.
#' @param reference_date Date reference for recency. Defaults to max(order_date).
#' @return List with 'customer_rfm' (data frame) and 'tier_summary' (data frame).
calc_rfm <- function(df, reference_date = NULL) {
  empty_rfm <- data.frame(
    customer_id = character(0),
    recency_days = integer(0),
    frequency_orders = integer(0),
    monetary_revenue = numeric(0),
    r_score = integer(0),
    f_score = integer(0),
    m_score = integer(0),
    rfm_segment = character(0),
    stringsAsFactors = FALSE
  )

  empty_tier <- data.frame(
    tier = character(0),
    customer_count = integer(0),
    total_revenue = numeric(0),
    avg_recency = numeric(0),
    avg_frequency = numeric(0),
    stringsAsFactors = FALSE
  )

  if (is.null(df) || nrow(df) == 0 || !"customer_id" %in% names(df)) {
    return(list(customer_rfm = empty_rfm, tier_summary = empty_tier))
  }

  ref_date <- if (is.null(reference_date)) max(df$order_date, na.rm = TRUE) else as.Date(reference_date)

  # Aggregate per customer
  # 1. Recency: days since last order
  last_dates <- aggregate(order_date ~ customer_id, data = df, FUN = max)
  last_dates$recency_days <- as.integer(ref_date - last_dates$order_date)

  # 2. Frequency: number of unique orders
  uniq_orders <- unique(df[, c("customer_id", "order_id")])
  freqs <- as.data.frame(table(customer_id = uniq_orders$customer_id), stringsAsFactors = FALSE)
  names(freqs)[2] <- "frequency_orders"

  # 3. Monetary: total revenue
  moneys <- aggregate(revenue ~ customer_id, data = df, FUN = sum)
  names(moneys)[2] <- "monetary_revenue"

  rfm <- merge(last_dates[, c("customer_id", "recency_days")], freqs, by = "customer_id")
  rfm <- merge(rfm, moneys, by = "customer_id")
  rfm$monetary_revenue <- round(rfm$monetary_revenue, 2)

  # Assign quintile scores (1 to 5)
  assign_score <- function(x, reverse = FALSE) {
    if (length(unique(x)) < 5) {
      ranks <- rank(x, ties.method = "min")
      return(as.integer(ceiling(ranks / length(ranks) * 5)))
    }
    q <- quantile(x, probs = seq(0.2, 0.8, by = 0.2), na.rm = TRUE)
    scores <- findInterval(x, q) + 1L
    if (reverse) {
      scores <- 6L - scores
    }
    scores
  }

  rfm$r_score <- assign_score(rfm$recency_days, reverse = TRUE) # Lower recency days = higher score
  rfm$f_score <- assign_score(rfm$frequency_orders, reverse = FALSE)
  rfm$m_score <- assign_score(rfm$monetary_revenue, reverse = FALSE)

  # Assign Segment Tiers
  rfm$rfm_segment <- vapply(seq_len(nrow(rfm)), function(i) {
    r <- rfm$r_score[i]
    f <- rfm$f_score[i]
    m <- rfm$m_score[i]

    if (r >= 4 && f >= 4) {
      "Champions"
    } else if (r >= 3 && f >= 3) {
      "Loyal Customers"
    } else if (r >= 4 && f <= 2) {
      "Recent New Customers"
    } else if (r >= 3 && m >= 3) {
      "Potential Loyalists"
    } else if (r <= 2 && f >= 3) {
      "At Risk"
    } else if (r <= 2 && f <= 2) {
      "Hibernating / Lost"
    } else {
      "Needs Attention"
    }
  }, character(1))

  # Tier summary
  tier_summary <- aggregate(
    cbind(monetary_revenue, recency_days, frequency_orders) ~ rfm_segment,
    data = rfm,
    FUN = function(x) c(sum = sum(x), mean = mean(x), count = length(x))
  )

  # Reshape tier summary cleanly
  tiers <- unique(rfm$rfm_segment)
  tier_list <- lapply(tiers, function(t) {
    sub_t <- rfm[rfm$rfm_segment == t, ]
    data.frame(
      tier = t,
      customer_count = nrow(sub_t),
      total_revenue = round(sum(sub_t$monetary_revenue), 2),
      avg_recency = round(mean(sub_t$recency_days), 1),
      avg_frequency = round(mean(sub_t$frequency_orders), 1),
      stringsAsFactors = FALSE
    )
  })

  tier_df <- do.call(rbind, tier_list)
  tier_df <- tier_df[order(-tier_df$total_revenue), ]
  rownames(tier_df) <- NULL

  list(customer_rfm = rfm, tier_summary = tier_df)
}

#' Calculate Category Breakdown Summary
#'
#' @param df Sales data frame.
#' @return Data frame sorted by revenue descending.
calc_category_breakdown <- function(df) {
  if (is.null(df) || nrow(df) == 0 || !"category" %in% names(df)) {
    return(data.frame(
      category = character(0),
      revenue = numeric(0),
      orders = integer(0),
      units_sold = integer(0),
      profit = numeric(0),
      share_pct = numeric(0),
      stringsAsFactors = FALSE
    ))
  }

  cats <- unique(df$category)
  tot_rev <- sum(df$revenue, na.rm = TRUE)

  res <- lapply(cats, function(cat_name) {
    sub_df <- df[df$category == cat_name, ]
    rev_val <- sum(sub_df$revenue, na.rm = TRUE)
    data.frame(
      category = cat_name,
      revenue = round(rev_val, 2),
      orders = length(unique(sub_df$order_id)),
      units_sold = sum(sub_df$quantity, na.rm = TRUE),
      profit = round(sum(sub_df$profit_estimate, na.rm = TRUE), 2),
      share_pct = if (tot_rev > 0) round((rev_val / tot_rev) * 100, 1) else 0.0,
      stringsAsFactors = FALSE
    )
  })

  out <- do.call(rbind, res)
  out <- out[order(-out$revenue), ]
  rownames(out) <- NULL
  out
}

#' Calculate Top Products Summary
#'
#' @param df Sales data frame.
#' @param n Number of top products to return.
#' @return Data frame with product metrics.
calc_top_products <- function(df, n = 10) {
  if (is.null(df) || nrow(df) == 0 || !"product_name" %in% names(df)) {
    return(data.frame(
      product_name = character(0),
      category = character(0),
      revenue = numeric(0),
      quantity = integer(0),
      orders = integer(0),
      stringsAsFactors = FALSE
    ))
  }

  prods <- unique(df$product_name)
  res <- lapply(prods, function(p_name) {
    sub_df <- df[df$product_name == p_name, ]
    data.frame(
      product_name = p_name,
      category = sub_df$category[1],
      revenue = round(sum(sub_df$revenue, na.rm = TRUE), 2),
      quantity = sum(sub_df$quantity, na.rm = TRUE),
      orders = length(unique(sub_df$order_id)),
      stringsAsFactors = FALSE
    )
  })

  out <- do.call(rbind, res)
  out <- out[order(-out$revenue), ]
  if (nrow(out) > n) {
    out <- out[seq_len(n), ]
  }
  rownames(out) <- NULL
  out
}

#' Calculate Geography Breakdown Summary
#'
#' @param df Sales data frame.
#' @param level 'region' or 'country'.
#' @return Data frame of geographic metrics.
calc_geography_summary <- function(df, level = c("region", "country")) {
  level <- match.arg(level)

  if (is.null(df) || nrow(df) == 0 || !level %in% names(df)) {
    return(data.frame(
      location = character(0),
      revenue = numeric(0),
      orders = integer(0),
      customers = integer(0),
      aov = numeric(0),
      stringsAsFactors = FALSE
    ))
  }

  locs <- unique(df[[level]])
  tot_rev <- sum(df$revenue, na.rm = TRUE)

  res <- lapply(locs, function(loc) {
    sub_df <- df[df[[level]] == loc, ]
    rev_val <- sum(sub_df$revenue, na.rm = TRUE)
    ord_val <- length(unique(sub_df$order_id))
    data.frame(
      location = loc,
      revenue = round(rev_val, 2),
      orders = ord_val,
      customers = length(unique(sub_df$customer_id)),
      aov = if (ord_val > 0) round(rev_val / ord_val, 2) else 0.0,
      share_pct = if (tot_rev > 0) round((rev_val / tot_rev) * 100, 1) else 0.0,
      stringsAsFactors = FALSE
    )
  })

  out <- do.call(rbind, res)
  out <- out[order(-out$revenue), ]
  rownames(out) <- NULL
  out
}

#' Calculate Sales Trends
#'
#' Groups revenue and orders by specified granularity.
#'
#' @param df Sales data frame.
#' @param granularity 'monthly', 'weekly', or 'daily'.
#' @return Data frame of date period and aggregated values.
calc_sales_trends <- function(df, granularity = c("monthly", "weekly", "daily")) {
  granularity <- match.arg(granularity)

  if (is.null(df) || nrow(df) == 0 || !"order_date" %in% names(df)) {
    return(data.frame(
      period = character(0),
      period_date = as.Date(character(0)),
      revenue = numeric(0),
      orders = integer(0),
      aov = numeric(0),
      stringsAsFactors = FALSE
    ))
  }

  dates <- as.Date(df$order_date)

  if (granularity == "monthly") {
    periods <- format(dates, "%Y-%m")
    period_dates <- as.Date(paste0(periods, "-01"))
  } else if (granularity == "weekly") {
    # Round down to start of week (Monday)
    wday_num <- as.integer(format(dates, "%u")) # 1=Mon, 7=Sun
    period_dates <- dates - (wday_num - 1)
    periods <- format(period_dates, "%Y-W%V")
  } else { # daily
    period_dates <- dates
    periods <- format(dates, "%Y-%m-%d")
  }

  df_temp <- data.frame(
    period = periods,
    period_date = period_dates,
    revenue = df$revenue,
    order_id = df$order_id,
    stringsAsFactors = FALSE
  )

  u_periods <- unique(df_temp$period)
  res <- lapply(u_periods, function(p) {
    sub_df <- df_temp[df_temp$period == p, ]
    rev_val <- sum(sub_df$revenue, na.rm = TRUE)
    ord_val <- length(unique(sub_df$order_id))
    data.frame(
      period = p,
      period_date = sub_df$period_date[1],
      revenue = round(rev_val, 2),
      orders = ord_val,
      aov = if (ord_val > 0) round(rev_val / ord_val, 2) else 0.0,
      stringsAsFactors = FALSE
    )
  })

  out <- do.call(rbind, res)
  out <- out[order(out$period_date), ]
  rownames(out) <- NULL
  out
}

#' Calculate Year-over-Year Monthly Comparison
#'
#' Compares monthly revenue and order metrics across different years.
#'
#' @param df Sales data frame with 'year', 'month_name', 'revenue', 'order_id'.
#' @return Data frame with month name, year, revenue, and orders.
calc_yoy_comparison <- function(df) {
  if (is.null(df) || nrow(df) == 0 || !"year" %in% names(df)) {
    return(data.frame(
      month_name = character(0),
      month_num = integer(0),
      year = integer(0),
      revenue = numeric(0),
      orders = integer(0),
      stringsAsFactors = FALSE
    ))
  }

  month_levels <- c("Jan", "Feb", "Mar", "Apr", "May", "Jun",
                    "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")

  years <- sort(unique(df$year))
  grid <- expand.grid(month_num = 1:12, year = years, stringsAsFactors = FALSE)
  grid$month_name <- month_levels[grid$month_num]

  df$m_num <- as.integer(format(df$order_date, "%m"))

  res <- lapply(seq_len(nrow(grid)), function(i) {
    yr <- grid$year[i]
    mn <- grid$month_num[i]
    m_name <- grid$month_name[i]

    sub_df <- df[df$year == yr & df$m_num == mn, ]
    data.frame(
      month_name = m_name,
      month_num = mn,
      year = yr,
      revenue = round(sum(sub_df$revenue, na.rm = TRUE), 2),
      orders = length(unique(sub_df$order_id)),
      stringsAsFactors = FALSE
    )
  })

  out <- do.call(rbind, res)
  out$month_name <- factor(out$month_name, levels = month_levels)
  out <- out[order(out$year, out$month_num), ]
  rownames(out) <- NULL
  out
}
