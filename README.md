# E-Commerce Sales Performance Dashboard

A production-quality, responsive executive sales performance dashboard built in **R** using **Shiny** and modern **bslib** (Bootstrap 5). The application provides real-time business intelligence across revenue, order volumes, customer retention, product lines, geographic distribution, and temporal trends.

---

## Key Features

### 1. Global Reactive Filters (Sidebar)
- **Order Date Range**: Flexible dual-calendar picker with automatic bounds constrained to the data date window.
- **Product Category**: Multi-select dropdown with token removal (Electronics, Furniture, Office Supplies, Apparel, Accessories).
- **Sales Region**: Multi-select dropdown covering global commercial zones (North America, Europe, Asia-Pacific, Latin America, Middle East & Africa).
- **Customer Segment**: Multi-select dropdown filtering by business tier (Consumer, Corporate, Home Office, Small Business).
- **Order Status**: Checkbox group for transaction status (Completed, Returned, Cancelled).
- **Reset All Filters**: Instant one-click action to reset all controls to default full-catalog selection.
- **Dynamic Record Counter**: Real-time counter showing active matching transactions vs total historical volume.

### 2. Multi-Page Navigation
1. **Overview**:
   - 6 KPI Value Boxes: Total Revenue, Total Orders, Average Order Value (AOV), Unique Customers, Return Rate %, and Period-over-Period Growth %.
   - Monthly Revenue & Performance Trend: Interactive Plotly area/spline line chart with currency formatting and hover tooltips.
2. **Products**:
   - Top 10 Products by Revenue: Ranked horizontal bar chart highlighting bestselling items.
   - Revenue by Product Category: Categorical revenue breakdown.
   - Category Revenue Share: Interactive donut chart displaying percentage contribution.
   - Revenue vs. Quantity Ordered: Scatter plot showing pricing dynamics and bulk purchase behavior.
3. **Customers**:
   - Customer KPI Highlights: Repeat Purchase Rate %, Active Buyers, and Top Performing Segment.
   - Segment Breakdown: Revenue and order volume by Consumer vs Corporate accounts.
   - New vs. Returning Buyers: Retention breakdown comparing first-time buyers against repeat purchasers.
   - RFM Segmentation Table: Full Recency, Frequency, and Monetary scoring summary table (Champions, Loyal Customers, Potential Loyalists, At Risk, Hibernating).
4. **Geography**:
   - Top Region & Top Country KPIs with market share statistics.
   - Revenue by Continental Region: Horizontal bar visualization.
   - Top Global Markets: Ranked country-level revenue analysis.
5. **Trends**:
   - Granularity Toggle: Instant switching between **Monthly**, **Weekly**, and **Daily** sales aggregation.
   - Seasonality Heatmap: Two-dimensional matrix of Day of Week (Monday–Sunday) vs Month (Jan–Dec) mapping peak ordering periods.
   - Year-over-Year Comparison: Grouped multi-year monthly comparison bars (2024 vs 2025).
6. **Data Explorer**:
   - Searchable, sortable, paginated **DT** data table with column-level filtering.
   - Export Filtered CSV: Direct download button allowing analysts to extract exactly what they filtered in the UI.

---

## Architecture & Code Structure

```text
ecommerce_sales_dashboard/
├── app.R                          # Main application entry point (UI layout and reactive server graph)
├── R/
│   ├── generate_synthetic_data.R  # Realistic synthetic sales dataset generator (seed 42)
│   ├── data_prep.R                # Data ingestion, cleaning, date parsing, and derived metrics
│   ├── kpi_functions.R            # Pure functional calculations (revenue, AOV, RFM, growth, geography)
│   ├── plot_functions.R           # Reusable Plotly visualizations with built-in empty-state handlers
│   ├── mod_overview.R             # Overview page Shiny module
│   ├── mod_products.R             # Products analytics Shiny module
│   ├── mod_customers.R            # Customers & RFM Shiny module
│   ├── mod_geography.R            # Geography analytics Shiny module
│   ├── mod_trends.R               # Trends & Seasonality Shiny module
│   └── mod_data.R                 # Data Explorer & CSV export Shiny module
├── data/
│   └── ecommerce_sales.csv        # 20,000+ orders across 2 full years (2024-2025)
├── tests/
│   ├── testthat.R                 # testthat test runner entrypoint
│   ├── test_app_integration.R     # End-to-end integration and dplyr cross-check suite
│   └── testthat/
│       ├── test_data_prep.R       # Data cleaning, type casting, date parsing unit tests
│       ├── test_kpis.R            # KPI mathematics, AOV, returns, growth unit tests
│       ├── test_rfm_and_segments.R# RFM scoring, new vs returning, category tests
│       ├── test_trends_and_plots.R# Trend aggregation, seasonality, empty state plot tests
│       ├── test_edge_cases.R      # Zero-row slices, single-day range, dplyr verification
│       └── test_app_reactivity.R  # Shiny testServer reactive graph & CSV export tests
├── BUGLOG.md                      # Comprehensive log of all bugs caught and resolved
├── install_packages.R             # Dependency installation and verification script
├── .lintr                         # Lintr project configuration
├── .here                          # Project root anchor for robust path resolution
└── README.md                      # Documentation and operational manual
```

---

## Setup & Quick Start

### 1. Prerequisites
Ensure R (version 4.1 or higher) is installed on your machine.
Verify your R installation:
```bash
R --version
```

### 2. Install Required Packages
Run the automated installation script:
```bash
Rscript install_packages.R
```
The script installs and verifies:
`shiny`, `bslib`, `bsicons`, `DT`, `plotly`, `ggplot2`, `dplyr`, `readr`, `tidyr`, `lubridate`, `scales`, `here`, `testthat`, and `lintr`.

### 3. Launch the Application
Start the Shiny dashboard with a single command:
```bash
Rscript -e "shiny::runApp(launch.browser=TRUE)"
```
Or run headlessly on a designated port:
```bash
Rscript -e "shiny::runApp(port=8080, host='0.0.0.0', launch.browser=FALSE)"
```

---

## Running Quality Assurance & Test Suites

### Run Full Unit Test Suite (120+ Tests)
```bash
Rscript -e "testthat::test_dir('tests/testthat')"
```

### Run End-to-End Integration & dplyr Cross-Check
```bash
Rscript tests/test_app_integration.R
```

### Run Static Code Analysis (Linter)
```bash
Rscript -e "stopifnot(length(lintr::lint_dir()) == 0); cat('Zero lints!\n')"
```

---

## Key Assumptions & Business Logic

1. **Revenue Recognition**:
   - `revenue = round(quantity * unit_price * (1 - discount), 2)`.
   - On the Overview page, the primary "Total Revenue" KPI reflects total gross revenue of all active filtered orders, while the secondary badge highlights realized revenue specifically from `Completed` orders.
2. **Estimated Profit**:
   - Profit is calculated using category-specific industry benchmarks (Electronics: 28%, Furniture: 38%, Office Supplies: 45%, Apparel: 42%, Accessories: 50%) minus estimated packaging/shipping overhead (`shipping_cost * 0.15`).
3. **Period-over-Period Growth**:
   - Compares total revenue of the filtered duration against an immediately preceding period of identical duration (e.g., if a 30-day window is selected from June 1 to June 30, the prior period is May 2 to May 31).
4. **Repeat Purchase Rate**:
   - Evaluates the percentage of unique customers who placed more than 1 order within the selected slice: `(repeat_customers / total_unique_customers) * 100`.
5. **New vs. Returning Customers**:
   - A customer is classified as "New" if their very first historical purchase occurred within the active filter window. If they had an order prior to the start of the filter window, they are counted as "Returning".
6. **Defensive Filtering**:
   - When a user deselects all options in a filter (e.g. unchecks all statuses or removes all categories), the dashboard does not throw an error; instead, it safely renders an empty dataset (0 records) and displays readable empty-state messages on all charts.
