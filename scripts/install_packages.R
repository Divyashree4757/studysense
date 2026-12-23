# =====================================================================
# scripts/install_packages.R
# Installs every package the application needs. Run ONCE, from the
# project folder, in the RStudio Console:
#   source("scripts/install_packages.R")
# Works from RStudio AND from a terminal (Rscript scripts/install_packages.R)
# =====================================================================

options(repos = c(CRAN = "https://cloud.r-project.org"))   # download server

pkgs <- c(
  # App framework & UI
  "shiny", "bslib", "shinyjs", "plotly", "DT", "htmltools",
  # Data processing
  "dplyr", "tidyr", "readr", "readxl", "jsonlite",
  # Visualisation
  "ggplot2", "gridExtra",
  # Statistics & machine learning
  "psych", "broom", "car", "caret", "randomForest",
  # Database & security
  "DBI", "RSQLite", "sodium",
  # Reports
  "rmarkdown", "knitr", "writexl",
  # Testing, versions, deployment
  "testthat", "renv", "rsconnect"
)

missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) {
  message("Installing: ", paste(missing, collapse = ", "))
  install.packages(missing, repos = "https://cloud.r-project.org")
} else message("All packages are already installed.")

# Optional: only needed for a cloud PostgreSQL database (DB_DRIVER=postgres)
# install.packages("RPostgres", repos = "https://cloud.r-project.org")

ok <- vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)
if (all(ok)) message("\nSUCCESS: all ", length(pkgs), " packages are ready.") else
  message("\nFAILED to install: ", paste(pkgs[!ok], collapse = ", "))
