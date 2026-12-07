# Indicator sweep: every indicator, three views, every output --------------
#
# Steps through each indicator in data/app_data.rds for the world, a region
# and a country (rotating through years and the scatter's comparison
# variables) and renders every output, reporting any error. "No data" and
# "Not enough data" messages are expected and not counted. A first check for
# #4, before shinytest2.
#
# Run from the project root, with the app's renv library:
#   Rscript tests/indicator-sweep.R

suppressMessages(library(shiny))
errs <- character(); .d <- readRDS("data/app_data.rds"); ids <- .d$indicators$id; xs <- .d$compare$id
testServer(shiny::shinyAppDir("."), {
  outs <- c("vb_score", "vb_change", "vb_rank", "indicator_about", "map-title",
            "trend-plot", "ranking-plot", "scatter-plot", "scatter-footer", "table-table", "table-about")
  session$setInputs(year = 2025, region = "Global", country = "", fixed_axis = TRUE,
                    dark_mode = "light", indicator = ids[1], `scatter-x` = "gdp_pc")
  for (k in seq_along(ids)) {
    sc <- list(list(region = "Global", country = ""), list(region = "Sub-Saharan Africa", country = ""),
               list(region = "Global", country = c("IND", "BRA", "NOR", "SOL", "SSD")[k %% 5 + 1]))
    for (s in sc) {
      session$setInputs(indicator = ids[k], region = s$region, country = s$country,
                        year = c(2025, 1990, 2010, 2023)[k %% 4 + 1], `scatter-x` = xs[k %% length(xs) + 1])
      for (o in outs) {
        r <- tryCatch({ output[[o]]; "ok" }, error = function(e) conditionMessage(e))
        if (r != "ok" && !grepl("No data|Not enough", r)) errs <<- c(errs, paste(ids[k], s$country, o, r))
      }
    }
  }
})
cat(length(errs), "errors\n"); print(head(unique(errs), 30))
if (length(errs)) quit(status = 1)
