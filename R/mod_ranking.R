# Ranking bar chart module ---------------------------------------------------
#
# Global scope:  regional averages (click a bar to select that region)
# Region scope:  countries in the region (click a bar to select a country)
# Country scope: countries in the country's region, selected one highlighted

mod_ranking_ui <- function(id) {
  ns <- NS(id)
  card(
    full_screen = TRUE,
    height = 480,
    card_header(textOutput(ns("title"), inline = TRUE)),
    # A few bars (the six regions) fill the card; many bars (a region's
    # countries) get a fixed height per bar and the card scrolls
    card_body(class = "overflow-y-auto", uiOutput(ns("plot_ui"), fill = TRUE)),
    card_footer(class = "small text-body-secondary", "Click a bar to select it.")
  )
}

# Returns a reactive: list(type = "region"|"country", value, at) on bar click
mod_ranking_server <- function(id, panel, year, indicator, scope, mode) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    bars <- reactive({
      ind <- indicator(); sc <- scope()
      this_year <- panel[panel$year == year(), ]
      if (sc$type == "global") {
        this_year |>
          dplyr::filter(!is.na(.data[[ind]])) |>
          dplyr::summarize(value = mean(.data[[ind]]), n = dplyr::n(), .by = region) |>
          dplyr::transmute(label = region, key = region, value, type = "region",
                           highlight = FALSE, hover = paste0(n, " countries")) |>
          dplyr::arrange(value)
      } else {
        this_year |>
          dplyr::filter(region == sc$region, !is.na(.data[[ind]])) |>
          dplyr::transmute(label = short_name, key = iso3c, value = .data[[ind]],
                           type = "country",
                           highlight = iso3c == (sc$iso3c %||% ""),
                           hover = country_name) |>
          dplyr::arrange(value)
      }
    })

    output$title <- renderText({
      sc <- scope()
      where <- if (sc$type == "global") "Regions" else sc$region
      paste0(where, ", ", year())
    })

    # Only rebuild the output container when its height changes: NA = fill the card
    plot_height <- reactiveVal(NA)
    observe({
      n <- nrow(bars())
      h <- if (n <= 12) NA else 22 * n + 60
      if (!identical(h, isolate(plot_height()))) plot_height(h)
    })
    output$plot_ui <- renderUI({
      h <- plot_height()
      if (is.na(h)) plotlyOutput(ns("plot"), height = "100%", fill = TRUE)
      else plotlyOutput(ns("plot"), height = paste0(h, "px"), fill = FALSE)
    })

    output$plot <- renderPlotly({
      tk <- tokens(mode()); d <- bars()
      validate(need(nrow(d) > 0, "No data for this selection."))
      d$label <- factor(d$label, levels = d$label)  # keep sorted order

      plot_ly(
        d, x = ~value, y = ~label, type = "bar", orientation = "h",
        customdata = ~paste(type, key, sep = "|"),
        marker = list(
          color = ifelse(d$highlight, tk$accent, tk$scope),
          cornerradius = 4
        ),
        text = ~hover, textposition = "none",
        hovertemplate = paste0("<b>%{text}</b><br>%{x:.", indicator_digits(indicator()) + 1,
                               "f}<extra></extra>"),
        source = ns("plot")
      ) |>
        layout(
          bargap = 0.25,
          xaxis = list(title = list(text = indicator_label(indicator())),
                       range = indicator_range(indicator()), fixedrange = TRUE),
          yaxis = list(title = "", fixedrange = TRUE, tickfont = list(size = 11),
                       automargin = TRUE)
        ) |>
        style_plotly(mode()) |>
        event_register("plotly_click")
    })

    clicked <- reactiveVal(NULL)
    click_event <- reactive(suppressWarnings(event_data("plotly_click", source = ns("plot"))))
    observeEvent(click_event(), {
      cd <- click_event()$customdata
      if (length(cd)) {
        parts <- strsplit(cd[[1]], "|", fixed = TRUE)[[1]]
        clicked(list(type = parts[1], value = parts[2], at = Sys.time()))
      }
    })
    clicked
  })
}
