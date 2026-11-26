# Bug Log & Quality Assurance Report

This log documents all bugs, runtime issues, lint warnings, and edge-case anomalies identified and resolved during the iterative development and QA cycle of the **E-Commerce Sales Performance Dashboard**.

---

### Bug 1: Project Root Directory Resolution in Test Runners
- **Component**: `tests/testthat/` & `here::here()`
- **Severity**: High (Blocked test suite execution)
- **Symptom**: `source(here::here("R", "data_prep.R"))` failed with:
  ```
  cannot open file '/Users/anusarvsaini/Desktop/R project/tests/testthat/R/data_prep.R': No such file or directory
  ```
- **Root Cause**: The workspace lacked root indicator files (`.here`, `.Rproj`, `.git`). When `testthat::test_dir()` ran, `here::here()` could not find a recognized root above `tests/testthat`, misidentifying `tests/testthat` as the root.
- **Resolution**: Created `.here` and `ecommerce_dashboard.Rproj` in the project root directory. All paths now resolve relative to the true project root across CLI commands, background processes, and test suites.

---

### Bug 2: Missing Optional Column Handling in Data Preparation Pipeline
- **Component**: `R/data_prep.R` (`clean_sales_data`)
- **Severity**: Medium (Data ingestion failure on partial schemas)
- **Symptom**: `clean_sales_data()` threw runtime error:
  ```
  Error in `$<-.data.frame`(`*tmp*`, "discount", value = numeric(0)): replacement has 0 rows, data has 4
  ```
- **Root Cause**: Calling `df$discount <- suppressWarnings(as.numeric(df$discount))` when `discount` is not present in the input data frame resulted in `as.numeric(NULL) == numeric(0)`. In base R, assigning a 0-length vector to a 4-row data frame triggers an error.
- **Resolution**: Implemented defensive default guards in `clean_sales_data()` for `discount`, `shipping_cost`, `order_status`, `product_id`, and `product_name`, initializing default vectors when columns are absent prior to type coercion.

---

### Bug 3: Non-Exported UI Tag Namespace Invocation (`shiny::small`)
- **Component**: `app.R` (Sidebar Filter Badge)
- **Severity**: Critical (Application crashed on launch)
- **Symptom**: Headless launch threw:
  ```
  Error: 'small' is not an exported object from 'namespace:shiny'
  ```
- **Root Cause**: `small` is an HTML tag located in `shiny::tags$small()`, not directly exported as a top-level function from the `shiny` namespace.
- **Resolution**: Updated `shiny::small(...)` to `shiny::tags$small(...)` in `app.R`.

---

### Bug 4: Unqualified HTML Paragraph Tags in Shiny Modules
- **Component**: `R/mod_overview.R`, `R/mod_customers.R`, `R/mod_geography.R`
- **Severity**: Low (Potential namespace collision / masking)
- **Symptom**: Bare `p(...)` calls relied on implicit global search path.
- **Root Cause**: Unqualified tag functions can conflict with package imports or base functions.
- **Resolution**: Explicitly qualified all paragraph tags with `shiny::tags$p(...)`.

---

### Bug 5: Plotly Console Warnings on Empty-State Initialization
- **Component**: `R/plot_functions.R` (`plot_empty_state`)
- **Severity**: Low (Console warning spam)
- **Symptom**: 24 console warnings:
  ```
  No trace type specified: Based on info supplied, a 'scatter' trace seems appropriate.
  No scatter mode specified: Setting the mode to markers.
  ```
- **Root Cause**: `plot_empty_state()` initialized an empty plot with `plotly::plot_ly()` without explicit `type` or `mode` arguments. Plotly inspected the layout and guessed trace attributes, emitting warnings.
- **Resolution**: Updated the initialization to `plotly::plot_ly(type = "scatter", mode = "markers", visible = FALSE)`, completely silencing trace inference warnings.

---

### Bug 6: Premature Reactive Filter Zeroing on App Initialization
- **Component**: `app.R` (`filtered_data_r`)
- **Severity**: Medium (Brief empty-state glitch on startup)
- **Symptom**: During initial startup in `testServer`, `output$filter_count_text` temporarily reported `0 / 19,955`.
- **Root Cause**: Before browser client input bindings initialize, `input$filter_category` is `NULL`. The filtering logic treated `NULL` identically to an empty user selection (`character(0)`), immediately filtering the dataset to 0 rows.
- **Resolution**: Adjusted filter defaults to fall back to the full set of choices (`all_categories`, `all_regions`, etc.) when inputs are `NULL` on startup, while strictly returning 0 rows when the user intentionally clears an input to `character(0)`.

---

### Bug 7: Trailing Decimal Zero Suppression in Currency KPIs
- **Component**: `R/mod_overview.R` (`output$kpi_revenue`)
- **Severity**: Low (Visual inconsistency)
- **Symptom**: Empty filter state formatted revenue as `"$0"` rather than standard monetary representation `"$0.00"`.
- **Root Cause**: `format(round(0, 2))` omits trailing zeroes unless `nsmall = 2` is explicitly specified.
- **Resolution**: Added `nsmall = 2` to `format(round(rev_val, 2), nsmall = 2, big.mark = ",")`.

---

### Bug 8: Linter Code Style and Vector Sequence Violations
- **Component**: Entire repository
- **Severity**: Style / QA Gate
- **Symptom**: `lintr::lint_dir()` reported 262 initial violations, including line length, SCREAMING_SNAKE_CASE naming, and `seq_linter` warnings.
- **Root Cause**: Lines exceeded width thresholds; constants `THEME_PALETTE` and `FONT_FAMILY` violated snake_case style; `1:length(x)` was used instead of safe `seq_along(x)`.
- **Resolution**:
  1. Configured `.lintr` with a standard 120-character line length and excluded one-time installation scripts.
  2. Renamed constants to `theme_palette` and `font_family`.
  3. Replaced `1:length(years)` and `1:min(...)` with safe constructs `seq_along(years)` and `seq_len(min(...))`.
  4. Wrapped strings and comments.
  5. Verified `lintr::lint_dir()` now returns 0 lints.
