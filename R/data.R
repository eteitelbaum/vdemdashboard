# Data -----------------------------------------------------------------------
# Loaded here rather than in app.R: Shiny sources R/ before app.R, and the
# functions defined in R/ look up these objects where R/ was sourced.

app_data       <- readRDS("data/app_data.rds")
countries      <- app_data$countries   # sf: one polygon per country
panel          <- app_data$panel       # country-year data frame
meta           <- app_data$meta
indicator_info <- app_data$indicators  # one row per V-Dem indicator (R/indicators.R)
compare_info   <- app_data$compare     # World Bank variables for the scatter
