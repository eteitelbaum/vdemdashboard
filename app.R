# Democracy Around the World — a V-Dem dashboard
#
# Files in R/ are sourced automatically by Shiny before this file runs.
# Build the data first with data-wrangling.qmd (creates data/app_data.rds).

library(shiny)
library(bslib)
library(bsicons)
library(leaflet)
library(plotly)
library(dplyr)
library(sf)

# Data -----------------------------------------------------------------------

# Loaded in R/data.R, so that the functions in R/ can see it too:
# countries, panel, meta, indicator_info, compare_info

country_lookup <- panel |>
  distinct(iso3c, country_name, region) |>
  arrange(country_name)

country_choices <- c(
  "Search countries" = "",
  setNames(country_lookup$iso3c, country_lookup$country_name)
)

# UI -------------------------------------------------------------------------

sidebar_ui <- sidebar(
  width = 300,
  sliderInput(
    "year", "Year",
    min = meta$first_year, max = meta$last_year, value = meta$last_year,
    step = 1, sep = "", ticks = FALSE,
    animate = animationOptions(interval = 900)
  ),
  indicator_menu("indicator", "Indicator", indicator_info, selected = "v2x_polyarchy"),
  uiOutput("indicator_about", class = "small text-body-secondary", style = "margin-top: -0.5rem"),
  radioButtons("region", "Region", choices = region_choices, selected = "Global"),
  selectizeInput("country", "Country", choices = country_choices),
  conditionalPanel(
    "input.country !== ''",
    actionLink("clear_country", label = tagList(bs_icon("x-circle"), "Clear country"),
               class = "small")
  ),
  input_switch("fixed_axis", "Fix trend axis to the full scale", value = FALSE),
  div(
    class = "small text-body-secondary mt-auto",
    paste0("Data: V-Dem v", meta$vdem_version, " (", meta$first_year, "–",
           meta$last_year, ") via vdemlite; World Bank.")
  )
)

dashboard_ui <- tagList(
  layout_column_wrap(
    width = "220px", fill = FALSE, class = "mb-3",
    uiOutput("vb_score", fill = TRUE),
    uiOutput("vb_change", fill = TRUE),
    uiOutput("vb_rank", fill = TRUE)
  ),
  layout_columns(
    col_widths = breakpoints(sm = 12, xl = c(7, 5)),
    fill = FALSE,
    mod_map_ui("map"),
    mod_trend_ui("trend")
  ),
  layout_columns(
    col_widths = breakpoints(sm = 12, xl = c(5, 7)),
    fill = FALSE,
    mod_ranking_ui("ranking"),
    mod_scatter_ui("scatter", compare_info)
  )
)

ui <- page_navbar(
  title = tags$span(class = "fw-semibold", bs_icon("globe-americas", class = "me-2"),
                    "Democracy Around the World"),
  window_title = "Democracy Around the World",
  theme = app_theme,
  sidebar = sidebar_ui,
  fillable = FALSE,
  navbar_options = navbar_options(bg = "#0e3d7e", theme = "dark"),
  nav_panel("Dashboard", icon = bs_icon("speedometer2"), dashboard_ui),
  nav_panel("Table", icon = bs_icon("table"), mod_table_ui("table")),
  nav_panel("About", icon = bs_icon("info-circle"), about_ui(meta)),
  nav_spacer(),
  nav_item(input_dark_mode(id = "dark_mode"))
)

# Server ---------------------------------------------------------------------

server <- function(input, output, session) {

  year      <- reactive(input$year)
  indicator <- reactive(req(input$indicator))

  # Description and scale under the dropdown
  output$indicator_about <- renderUI({
    ind <- indicator(); i <- match(ind, indicator_info$id)
    tagList(
      p(class = "mb-1", indicator_info$description[i]),
      p(class = "mb-0 fst-italic", indicator_scale_text(ind),
        if (nzchar(indicator_info$note[i])) paste0(". ", indicator_info$note[i], "."))
    )
  })
  mode      <- reactive(req(input$dark_mode))

  # What the dashboard is focused on: the world, a region, or one country.
  # A selected country takes precedence over the region radio buttons.
  scope <- reactive({
    iso <- input$country
    if (isTruthy(iso)) {
      row <- country_lookup[country_lookup$iso3c == iso, ]
      list(type = "country", iso3c = iso, name = row$country_name, region = row$region)
    } else if (input$region != "Global") {
      list(type = "region", region = input$region, name = input$region)
    } else {
      list(type = "global", name = "World")
    }
  })

  select_country <- function(iso) updateSelectizeInput(session, "country", selected = iso)

  # Choosing a region clears any selected country
  observeEvent(input$region, select_country(""), ignoreInit = TRUE)
  observeEvent(input$clear_country, select_country(""))

  # Modules --------------------------------------------------------------------

  map_click <- mod_map_server("map", countries, panel, year, indicator, scope, mode)
  mod_trend_server("trend", panel, year, indicator, scope, reactive(input$fixed_axis), mode)
  bar_click <- mod_ranking_server("ranking", panel, year, indicator, scope, mode)
  dot_click <- mod_scatter_server("scatter", panel, compare_info, year, indicator, scope, mode)
  mod_table_server("table", panel, year, indicator, scope)

  observeEvent(map_click(), select_country(map_click()$iso3c))
  observeEvent(dot_click(), select_country(dot_click()$iso3c))
  observeEvent(bar_click(), {
    click <- bar_click()
    if (click$type == "region") {
      updateRadioButtons(session, "region", selected = click$value)
    } else {
      select_country(click$value)
    }
  })

  # Value boxes ----------------------------------------------------------------

  base_year <- reactive(max(meta$first_year, year() - 10))

  # The focus series' value in a given year
  scope_value <- function(yr) {
    ind <- indicator(); sc <- scope()
    d <- panel[panel$year == yr, ]
    if (sc$type == "country") return(d[[ind]][d$iso3c == sc$iso3c][1])
    if (sc$type == "region") d <- d[d$region == sc$region, ]
    if (all(is.na(d[[ind]]))) NA_real_ else mean(d[[ind]], na.rm = TRUE)
  }

  output$vb_score <- renderUI({
    sc <- scope()
    icon <- switch(sc$type, global = "globe2", region = "map", country = "flag")
    title <- switch(sc$type, global = "World average", region = "Regional average", country = sc$name)
    value_box(
      title = title,
      value = fmt_score(scope_value(year()), indicator_digits(indicator())),
      showcase = bs_icon(icon),
      p(paste0(indicator_label(indicator()), ", ", year())),
      if (sc$type == "region") p(class = "small", sc$region)
    )
  })

  output$vb_change <- renderUI({
    now <- scope_value(year())
    # Compare with 10 years ago, or the first year with data if later
    # (e.g. South Sudan, independent since 2011)
    by <- base_year(); then <- scope_value(by)
    while (is.na(then) && by < year() - 1) { by <- by + 1; then <- scope_value(by) }
    delta <- now - then
    ind <- indicator()
    better <- indicator_better(ind)
    # "Little change": under 1% of the indicator's scale (0.01 on 0-1, 0.04 on 0-4)
    flat <- 0.01 * diff(indicator_range(ind))
    status <- if (is.na(delta)) "na" else if (abs(delta) < flat) "flat" else
      if (is.na(better)) "change" else if ((delta > 0) == better) "better" else "worse"
    worse <- isFALSE(better)
    value_box(
      title = paste("Change since", by),
      value = if (is.na(delta)) "No data" else
        sprintf(paste0("%+.", indicator_digits(ind), "f"), delta),
      showcase = switch(status,
        better = bs_icon("arrow-up-right-circle", class = "text-success"),
        worse  = bs_icon("arrow-down-right-circle", class = "text-danger"),
        bs_icon("dash-circle", class = "text-body-secondary")
      ),
      p(paste0(switch(status,
        better = "Improvement", worse = "Deterioration",
        change = if (delta > 0) "Increase" else "Decrease",
        flat = paste0("Little change (< ", flat, ")"), na = "Not enough data"
      ), if (worse && status %in% c("better", "worse")) " (lower is better)"))
    )
  })

  output$vb_rank <- renderUI({
    ind <- indicator(); sc <- scope()
    d <- panel[panel$year == year() & !is.na(panel[[ind]]), ]
    if (sc$type == "country") {
      r <- rank(-d[[ind]], ties.method = "min")[d$iso3c == sc$iso3c]
      value_box(
        title = "Global rank",
        value = if (length(r)) paste0(r, " of ", nrow(d)) else "No data",
        showcase = bs_icon("bar-chart-steps"),
        p("1 = highest score in ", year())
      )
    } else {
      if (sc$type == "region") d <- d[d$region == sc$region, ]
      top <- d[which.max(d[[ind]]), ]
      value_box(
        title = paste("Highest score", if (sc$type == "region") "in region" else "worldwide"),
        value = if (nrow(top)) top$country_name else "No data",
        showcase = bs_icon("trophy"),
        p(paste0(if (nrow(top)) fmt_score(top[[ind]], indicator_digits(ind) + 1), " · ",
                 nrow(d), " countries scored"))
      )
    }
  })
}

shinyApp(ui, server)
