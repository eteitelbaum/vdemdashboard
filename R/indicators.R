# Indicator metadata ---------------------------------------------------------
# `indicator_info` is the indicators table from data/app_data.rds (built by
# data-wrangling.qmd from indicators.csv and vdemlite's codebook): one row per
# indicator with id, label, topic, higher_is_better, expert, description,
# scale_min, scale_max, note. app.R assigns it after loading the data; the
# helpers below look it up when called.

ind_match <- function(id) match(id, indicator_info$id)

indicator_label  <- function(id) indicator_info$label[ind_match(id)]
indicator_better <- function(id) indicator_info$higher_is_better[ind_match(id)]  # TRUE, FALSE or NA
indicator_worse  <- function(id) isFALSE(indicator_better(id))
indicator_range  <- function(id) {
  i <- ind_match(id)
  c(indicator_info$scale_min[i], indicator_info$scale_max[i])
}

# Axis/score formatting: two decimals on 0-1 indices, one on wider scales
indicator_digits <- function(id) if (diff(indicator_range(id)) <= 1) 2 else 1

indicator_scale_text <- function(id) {
  i <- ind_match(id); r <- indicator_range(id)
  kind <- if (indicator_info$expert[i]) "Expert-coded, original scale" else "Index"
  dir <- switch(as.character(indicator_better(id)),
                "TRUE" = "higher is better", "FALSE" = "higher is worse", NULL)
  paste0(kind, ", ", r[1], " to ", r[2], if (!is.null(dir)) paste0(" (", dir, ")"))
}

# The indicator dropdown: grouped by topic in the order of indicators.csv.
# Each <option> carries its description in data-data, which selectize reads,
# so typing searches names and descriptions ("censorship", "torture", "press").
indicator_menu <- function(inputId, label, info, selected) {
  topics <- unique(info$topic)
  groups <- lapply(topics, function(t) {
    d <- info[info$topic == t, ]
    tags$optgroup(
      label = t,
      lapply(seq_len(nrow(d)), function(i) {
        tags$option(
          value = d$id[i],
          selected = if (d$id[i] == selected) NA,
          `data-data` = jsonlite::toJSON(
            list(value = d$id[i], text = d$label[i], desc = d$description[i], topic = t),
            auto_unbox = TRUE
          ),
          d$label[i]
        )
      })
    )
  })
  x <- selectizeInput(
    inputId, label, choices = selected,
    options = list(
      searchField = c("text", "desc"),
      lockOptgroupOrder = TRUE,
      maxOptions = 1000,
      placeholder = "Type to search, e.g. press, torture, courts"
    )
  )
  htmltools::tagQuery(x)$find("select")$empty()$append(groups)$allTags()
}

region_choices <- c(
  "Global",
  "Eastern Europe & Central Asia",
  "Latin America & Caribbean",
  "Middle East & North Africa",
  "Sub-Saharan Africa",
  "Western Europe & North America",
  "Asia & Pacific"
)

fmt_score <- function(x, digits = 2) {
  ifelse(is.na(x), "No data", formatC(x, format = "f", digits = digits))
}

fmt_dollars <- function(x) {
  ifelse(is.na(x), "No data", paste0("$", formatC(round(x), format = "d", big.mark = ",")))
}
