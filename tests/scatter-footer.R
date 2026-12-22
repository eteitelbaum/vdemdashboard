# Run from the project root with Rscript --vanilla tests/scatter-footer.R
source("R/mod_scatter.R")

panel <- data.frame(
  year = c(2024, rep(2025, 6)),
  iso3c = c("A", "A", "B", "C", "D", "E", "F"),
  country_name = c("Earlier", "Alpha", "Beta", "Gamma", "Zulu", "Delta", "No indicator"),
  score = c(1:6, NA)
)
x <- list(label = "GDP", year = 2025, source = "Test", scale = "log")
plotted <- panel[2:4, ]
note <- scatter_footer(panel, "score", 2025, x, plotted)
stopifnot(
  grepl("3 of 5 countries with indicator data included.", note, fixed = TRUE),
  grepl("Excluded for this comparison: Delta, Zulu.", note, fixed = TRUE),
  grepl("OLS regression line on log(x).", note, fixed = TRUE)
)

# An earlier comparison year must not change the indicator population.
x$year <- 2024
x$scale <- "log1p"
full <- scatter_footer(panel, "score", 2025, x, panel[2:6, ])
empty <- scatter_footer(panel, "score", 2025, x, plotted[0, ])
stopifnot(
  grepl("2024, the latest year", full, fixed = TRUE),
  grepl("5 of 5", full, fixed = TRUE),
  !grepl("Excluded", full),
  grepl("0 of 5", empty, fixed = TRUE),
  !grepl("OLS", empty)
)
