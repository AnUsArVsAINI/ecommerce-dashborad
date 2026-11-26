# install_packages.R
# Installs all required packages for the E-commerce Sales Performance Dashboard

required_packages <- c(
  "here",
  "dplyr",
  "readr",
  "tidyr",
  "lubridate",
  "scales",
  "ggplot2",
  "plotly",
  "shiny",
  "bslib",
  "bsicons",
  "DT",
  "testthat",
  "lintr"
)

cat("Checking package installation...\n")
installed <- rownames(installed.packages())
to_install <- setdiff(required_packages, installed)

if (length(to_install) > 0) {
  cat("Installing missing packages:", paste(to_install, collapse = ", "), "\n")
  options(repos = c(CRAN = "https://cloud.r-project.org"))
  install.packages(to_install, Ncpus = parallel::detectCores(), clean = TRUE)
} else {
  cat("All required packages are already installed.\n")
}

# Verify installation
installed_now <- rownames(installed.packages())
missing <- setdiff(required_packages, installed_now)
if (length(missing) > 0) {
  stop("Failed to install packages: ", paste(missing, collapse = ", "))
} else {
  cat("Successfully verified all packages are installed!\n")
}
