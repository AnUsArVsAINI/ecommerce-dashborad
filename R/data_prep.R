# R/data_prep.R
# Data preparation, cleaning, and derivation pipeline.

#' Parse Dates Robustly
#'
#' Attempts to parse a vector of dates using multiple common date formats.
#'
#' @param date_vec A character or Date vector.
#' @return A Date vector with valid dates or NA.
parse_dates_robustly <- function(date_vec) {
  if (inherits(date_vec, "Date")) {
    return(date_vec)
  }
  if (inherits(date_vec, "POSIXt")) {
    return(as.Date(date_vec))
  }

  char_vec <- trimws(as.character(date_vec))

  # Replace forward slashes with hyphens
  normalized <- gsub("/", "-", char_vec)

  parsed <- as.Date(normalized, format = "%Y-%m-%d")

  # Fallback for alternative formats if any are NA
  na_mask <- is.na(parsed) & !is.na(char_vec) & nzchar(char_vec)
  if (any(na_mask)) {
    # Try %m-%d-%Y or %d-%m-%Y
    fallback <- suppressWarnings(as.Date(normalized[na_mask], format = "%m-%d-%Y"))
    parsed[na_mask] <- fallback
  }

  parsed
}

#' Estimate Gross Margin by Category
#'
#' Returns estimated margin percentage for standard e-commerce categories.
#'
#' @param category Character vector of category names.
#' @return Numeric vector of profit margins (0.0 to 1.0).
get_category_margin <- function(category) {
  cat_lower <- tolower(trimws(category))
  margins <- numeric(length(cat_lower))

  margins[cat_lower == "electronics"] <- 0.28
  margins[cat_lower == "furniture"] <- 0.38
  margins[cat_lower == "office supplies"] <- 0.45
  margins[cat_lower == "apparel"] <- 0.42
  margins[cat_lower == "accessories"] <- 0.50

  # Default fallback for unknown categories
  margins[margins == 0] <- 0.35
  margins
}

#' Clean and Prepare E-commerce Sales Data
#'
#' Cleans raw e-commerce sales records, removes duplicates, handles missing values,
#' filters out invalid quantities/prices, and computes derived analytical fields.
#'
#' @param raw_df A data.frame containing raw sales data.
#' @return A cleaned data.frame (or tibble) with standard columns and derived fields.
clean_sales_data <- function(raw_df) {
  if (is.null(raw_df) || nrow(raw_df) == 0) {
    # Return empty structure with all expected output columns
    return(data.frame(
      order_id = character(0),
      order_date = as.Date(character(0)),
      customer_id = character(0),
      customer_segment = character(0),
      product_id = character(0),
      product_name = character(0),
      category = character(0),
      region = character(0),
      country = character(0),
      quantity = integer(0),
      unit_price = numeric(0),
      discount = numeric(0),
      payment_method = character(0),
      shipping_cost = numeric(0),
      order_status = character(0),
      revenue = numeric(0),
      profit_estimate = numeric(0),
      year = integer(0),
      quarter = character(0),
      month = character(0),
      month_name = character(0),
      weekday = character(0),
      stringsAsFactors = FALSE
    ))
  }

  df <- as.data.frame(raw_df, stringsAsFactors = FALSE)

  # 1. Remove duplicate records
  df <- unique(df)

  # 2. Trim string columns
  char_cols <- names(df)[vapply(df, is.character, logical(1))]
  for (col in char_cols) {
    df[[col]] <- trimws(df[[col]])
  }

  # 3. Filter missing essential keys
  valid_keys <- !is.na(df$order_id) & df$order_id != "" &
    !is.na(df$customer_id) & df$customer_id != ""
  df <- df[valid_keys, , drop = FALSE]

  if (nrow(df) == 0) {
    return(clean_sales_data(NULL))
  }

  # 4. Parse order dates
  df$order_date <- parse_dates_robustly(df$order_date)
  df <- df[!is.na(df$order_date), , drop = FALSE]

  if (nrow(df) == 0) {
    return(clean_sales_data(NULL))
  }

  # 5. Ensure numeric and optional columns exist before coercion
  if (is.null(df$quantity)) {
    return(clean_sales_data(NULL))
  }
  if (is.null(df$unit_price)) {
    return(clean_sales_data(NULL))
  }
  if (is.null(df$discount)) {
    df$discount <- 0
  }
  if (is.null(df$shipping_cost)) {
    df$shipping_cost <- 0
  }
  if (is.null(df$order_status)) {
    df$order_status <- "Completed"
  }
  if (is.null(df$product_id)) {
    df$product_id <- paste0("PROD-", seq_len(nrow(df)))
  }
  if (is.null(df$product_name)) {
    df$product_name <- "Unknown Product"
  }

  # Type coercion and cleaning for numeric columns
  df$quantity <- suppressWarnings(as.integer(df$quantity))
  df$unit_price <- suppressWarnings(as.numeric(df$unit_price))
  df$discount <- suppressWarnings(as.numeric(df$discount))
  df$shipping_cost <- suppressWarnings(as.numeric(df$shipping_cost))

  # 6. Filter negative or zero quantities and invalid unit prices
  df <- df[!is.na(df$quantity) & df$quantity > 0, , drop = FALSE]
  df <- df[!is.na(df$unit_price) & df$unit_price > 0, , drop = FALSE]

  if (nrow(df) == 0) {
    return(clean_sales_data(NULL))
  }

  # 7. Clamp and impute discount and shipping
  df$discount[is.na(df$discount)] <- 0
  df$discount[df$discount < 0] <- 0
  df$discount[df$discount > 1] <- 1

  df$shipping_cost[is.na(df$shipping_cost)] <- 0
  df$shipping_cost[df$shipping_cost < 0] <- 0

  # 8. Standardize order status
  valid_statuses <- c("Completed", "Cancelled", "Returned")
  status_match <- match(tolower(df$order_status), tolower(valid_statuses))
  df$order_status <- ifelse(is.na(status_match), "Completed", valid_statuses[status_match])

  # 9. Impute missing text columns if any
  if (is.null(df$customer_segment) || all(is.na(df$customer_segment))) {
    df$customer_segment <- "Consumer"
  } else {
    df$customer_segment[is.na(df$customer_segment) | df$customer_segment == ""] <- "Consumer"
  }

  if (is.null(df$category) || all(is.na(df$category))) {
    df$category <- "Other"
  } else {
    df$category[is.na(df$category) | df$category == ""] <- "Other"
  }

  if (is.null(df$region) || all(is.na(df$region))) {
    df$region <- "Unknown"
  } else {
    df$region[is.na(df$region) | df$region == ""] <- "Unknown"
  }

  if (is.null(df$country) || all(is.na(df$country))) {
    df$country <- "Unknown"
  } else {
    df$country[is.na(df$country) | df$country == ""] <- "Unknown"
  }

  if (is.null(df$payment_method) || all(is.na(df$payment_method))) {
    df$payment_method <- "Credit Card"
  } else {
    df$payment_method[is.na(df$payment_method) | df$payment_method == ""] <- "Credit Card"
  }

  # 10. Derived fields
  # revenue = quantity * unit_price * (1 - discount)
  df$revenue <- round(df$quantity * df$unit_price * (1 - df$discount), 2)

  # profit estimate = revenue * margin - shipping_cost * 0.15 (packaging/handling)
  cat_margin <- get_category_margin(df$category)
  df$profit_estimate <- round((df$revenue * cat_margin) - (df$shipping_cost * 0.15), 2)

  # Calendar and temporal derivations
  df$year <- as.integer(format(df$order_date, "%Y"))
  month_num <- as.integer(format(df$order_date, "%m"))
  df$quarter <- paste0("Q", (month_num - 1) %/% 3 + 1)
  df$month <- format(df$order_date, "%Y-%m")
  df$month_name <- format(df$order_date, "%b")
  df$weekday <- weekdays(df$order_date)

  rownames(df) <- NULL
  df
}

#' Load and Clean Sales Data from CSV
#'
#' @param filepath Path to the raw CSV file. Defaults to data/ecommerce_sales.csv.
#' @return Cleaned data frame.
load_and_clean_data <- function(filepath = NULL) {
  if (is.null(filepath)) {
    filepath <- here::here("data", "ecommerce_sales.csv")
  }

  if (!file.exists(filepath)) {
    # Generate data if not yet present
    source(here::here("R", "generate_synthetic_data.R"), local = TRUE)
    generate_ecommerce_dataset(output_file = filepath)
  }

  raw_df <- read.csv(filepath, stringsAsFactors = FALSE, check.names = FALSE)
  clean_sales_data(raw_df)
}
