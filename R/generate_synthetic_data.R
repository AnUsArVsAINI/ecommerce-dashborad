# R/generate_synthetic_data.R
# Script to generate a realistic synthetic e-commerce sales dataset.
# Set seed 42 as per requirement.

generate_ecommerce_dataset <- function(n_orders = 20000,
                                       output_file = here::here("data", "ecommerce_sales.csv")) {
  set.seed(42)

  # Ensure target directory exists
  out_dir <- dirname(output_file)
  if (!dir.exists(out_dir)) {
    dir.create(out_dir, recursive = TRUE)
  }

  # Product catalog definition
  products_db <- data.frame(
    product_id = paste0("PROD-", sprintf("%03d", 1:25)),
    product_name = c(
      "Ultra-Slim Laptop 15\"", "4K UHD Gaming Monitor 27\"",
      "Noise-Canceling Wireless Headphones", "Ergonomic Mechanical Keyboard",
      "Smart Fitness Watch Pro", "USB-C Multiport Dock", "1080p HD Pro Webcam",
      "Portable Bluetooth Speaker", "Ergonomic Executive Chair",
      "Electric Standing Desk 55\"", "Dual-Monitor Adjustable Arm",
      "3-Drawer Steel File Cabinet", "Breathable Mesh Task Chair",
      "Premium Gel Pen Set (12-pk)", "Hardcover Executive Notebook",
      "Heavy-Duty Desk Stapler", "Mesh Desk Organizer Set",
      "Thermal Shipping Label Printer", "Anti-Fatigue Standing Desk Mat",
      "Performance Dry-Fit Polo", "Premium Cotton Zip Hoodie",
      "All-Weather Travel Windbreaker", "Genuine Leather Laptop Sleeve",
      "Waterproof Commuter Backpack", "Fast Wireless Charging Pad"
    ),
    category = c(
      rep("Electronics", 8),
      rep("Furniture", 5),
      rep("Office Supplies", 6),
      rep("Apparel", 3),
      rep("Accessories", 3)
    ),
    base_price = c(
      1099.99, 389.99, 199.99, 89.99, 179.99, 69.99, 79.99, 49.99,
      349.99, 529.99, 79.99, 149.99, 189.99,
      16.99, 21.99, 19.99, 24.99, 109.99, 44.99,
      39.99, 59.99, 89.99, 49.99, 79.99, 29.99
    ),
    stringsAsFactors = FALSE
  )

  # Customer pool (~3,500 unique customers for realistic repeat purchase rate)
  n_customers <- 3500
  customer_ids <- paste0("CUST-", sprintf("%05d", 1:n_customers))
  customer_segments_pool <- sample(
    c("Consumer", "Corporate", "Home Office", "Small Business"),
    size = n_customers,
    replace = TRUE,
    prob = c(0.48, 0.28, 0.16, 0.08)
  )
  customer_map <- data.frame(
    customer_id = customer_ids,
    customer_segment = customer_segments_pool,
    stringsAsFactors = FALSE
  )

  # Geography definitions
  regions_countries <- list(
    "North America" = c("United States", "Canada", "Mexico"),
    "Europe" = c("United Kingdom", "Germany", "France", "Netherlands", "Spain"),
    "Asia-Pacific" = c("Japan", "Australia", "Singapore", "India", "South Korea"),
    "Latin America" = c("Brazil", "Argentina", "Chile", "Colombia"),
    "Middle East & Africa" = c("United Arab Emirates", "Saudi Arabia", "South Africa")
  )

  region_names <- names(regions_countries)
  region_weights <- c(0.40, 0.28, 0.18, 0.08, 0.06)

  # Date range: 2 full years (2024-01-01 to 2025-12-31)
  start_date <- as.Date("2024-01-01")
  end_date <- as.Date("2025-12-31")
  date_pool <- seq(start_date, end_date, by = "day")

  # Seasonality weighting: higher volume in Q4 (Nov, Dec holiday seasons) and end of quarter
  day_months <- as.integer(format(date_pool, "%m"))
  day_weights <- ifelse(
    day_months %in% c(11, 12),
    1.6,
    ifelse(day_months %in% c(10, 3, 6, 9), 1.2, 1.0)
  )

  # Generate orders
  sample_dates <- sample(date_pool, size = n_orders, replace = TRUE, prob = day_weights)
  # Mix in string date formats to test data cleaning robustness
  date_strings <- as.character(sample_dates)
  slash_idx <- sample(seq_len(n_orders), size = as.integer(n_orders * 0.05))
  date_strings[slash_idx] <- gsub("-", "/", date_strings[slash_idx])

  order_ids <- paste0("ORD-", sprintf("%06d", 100000 + seq_len(n_orders)))

  # Customer sampling with power-law distribution for repeat orders
  cust_probs <- 1 / (seq_len(n_customers)^0.65)
  cust_probs <- cust_probs / sum(cust_probs)
  sampled_cust_indices <- sample(seq_len(n_customers), size = n_orders, replace = TRUE, prob = cust_probs)
  sampled_cust <- customer_map[sampled_cust_indices, ]

  # Sample products
  sampled_prod_indices <- sample(seq_len(nrow(products_db)), size = n_orders, replace = TRUE)
  sampled_prods <- products_db[sampled_prod_indices, ]

  # Sample region and country
  sampled_regions <- sample(region_names, size = n_orders, replace = TRUE, prob = region_weights)
  sampled_countries <- vapply(sampled_regions, function(r) {
    countries <- regions_countries[[r]]
    sample(countries, size = 1)
  }, character(1))

  # Quantities: realistic distribution
  base_qty <- sample(c(1, 2, 3, 4, 5, 8, 10), size = n_orders, replace = TRUE,
                     prob = c(0.55, 0.22, 0.10, 0.05, 0.04, 0.02, 0.02))

  # Add slight variation to unit price (+/- 5%)
  price_variation <- round(runif(n_orders, 0.95, 1.05), 2)
  unit_prices <- round(sampled_prods$base_price * price_variation, 2)

  # Discounts: mostly 0%, then 5%, 10%, 15%, 20%
  discounts <- sample(c(0, 0.05, 0.10, 0.15, 0.20, 0.25), size = n_orders,
                      replace = TRUE, prob = c(0.52, 0.18, 0.14, 0.09, 0.05, 0.02))

  # Payment methods
  payment_methods <- sample(
    c("Credit Card", "PayPal", "Apple Pay", "Debit Card", "Bank Transfer"),
    size = n_orders,
    replace = TRUE,
    prob = c(0.46, 0.24, 0.16, 0.09, 0.05)
  )

  # Shipping costs
  shipping_costs <- round(runif(n_orders, 0, 25), 2)

  # Order status: realistic completed, returned, cancelled
  order_statuses <- sample(
    c("Completed", "Returned", "Cancelled"),
    size = n_orders,
    replace = TRUE,
    prob = c(0.85, 0.08, 0.07)
  )

  df <- data.frame(
    order_id = order_ids,
    order_date = date_strings,
    customer_id = sampled_cust$customer_id,
    customer_segment = sampled_cust$customer_segment,
    product_id = sampled_prods$product_id,
    product_name = sampled_prods$product_name,
    category = sampled_prods$category,
    region = sampled_regions,
    country = unname(sampled_countries),
    quantity = base_qty,
    unit_price = unit_prices,
    discount = discounts,
    payment_method = payment_methods,
    shipping_cost = shipping_costs,
    order_status = order_statuses,
    stringsAsFactors = FALSE
  )

  # Inject intentional data quality issues to test R/data_prep.R:
  # 1. A few negative and zero quantities (~0.3%)
  neg_idx <- sample(seq_len(n_orders), size = 30)
  df$quantity[neg_idx] <- sample(c(-3, -1, 0), size = 30, replace = TRUE)

  # 2. A few negative or NA unit prices (~0.1%)
  bad_price_idx <- sample(setdiff(seq_len(n_orders), neg_idx), size = 15)
  df$unit_price[bad_price_idx[1:8]] <- -10.0
  df$unit_price[bad_price_idx[9:15]] <- NA

  # 3. A few missing discounts / shipping costs (~0.3%)
  na_discount_idx <- sample(seq_len(n_orders), size = 40)
  df$discount[na_discount_idx] <- NA

  # 4. A few duplicate rows (~0.2%)
  dup_rows <- df[sample(seq_len(n_orders), size = 45), ]
  df <- rbind(df, dup_rows)

  # Write to CSV
  write.csv(df, output_file, row.names = FALSE)
  cat(sprintf("Generated synthetic dataset with %d rows written to %s\n", nrow(df), output_file))
  invisible(df)
}

if (sys.nframe() == 0) {
  generate_ecommerce_dataset()
}
