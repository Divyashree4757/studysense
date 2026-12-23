# =====================================================================
# R/0_config.R  -  Loaded first (files in R/ load in alphabetical order).
# Makes the settings in config/app_config.R available to every R/ file,
# including when Shiny loads the R/ folder automatically.
# =====================================================================
if (!exists("APP_CONFIG", inherits = TRUE)) source("config/app_config.R", local = FALSE)
