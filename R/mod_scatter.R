# Indicator vs. GDP scatter module -------------------------------------------
#
# All countries are always plotted. The scope is emphasised in blue (the whole
# world, or one region), everything else recedes to gray, and a selected
# country is drawn in orange with a direct label.

mod_scatter_ui <- function(id) {
  ns <- NS(id)
  card(
    full_screen = TRUE,
    height = 480,
    card_header(textOutput(ns("title"), inline = TRUE)),
    card_body(plotlyOutput(ns("plot"), height = "100%")),
    card_footer(
      class = "small text-body-secondary",
      "GDP per capita, PPP (constant international $), World Bank. Line: linear fit on log GDP."
    )
  )
}

mod_scatter_server <- function(id, panel, year, indicator, scope, mode) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    points <- reactive({
      ind <- indicator(); sc <- scope()
      d <- panel[panel$year == year() & !is.na(panel$gdp_pc) & !is.na(panel[[ind]]), ]
      d$value <- d[[ind]]
      d$group <- if (sc$type == "global") "scope" else ifelse(d$region == sc$region, "scope", "context")
      d$group[d$iso3c == (sc$iso3c %||% "")] <- "accent"
      d
    })

    output$title <- renderText(paste0(indicator_label(indicator()), " vs. income, ", year()))

    output$plot <- renderPlotly({
      tk <- tokens(mode()); d <- points(); sc <- scope()
      validate(need(nrow(d) >= 3, "Not enough GDP data for this year."))

      scope_name <- if (sc$type == "global") "All countries" else sc$region
      layers <- list(
        context = list(name = "Other regions", color = tk$context, size = 7),
        scope   = list(name = scope_name, color = tk$scope, size = 8),
        accent  = list(name = sc$name, color = tk$accent, size = 13)
      )

      # Trend line fitted across all countries
      fit <- lm(value ~ log(gdp_pc), data = d)
      grid <- data.frame(gdp_pc = exp(seq(log(min(d$gdp_pc)), log(max(d$gdp_pc)), length.out = 60)))
      grid$value <- predict(fit, grid)

      p <- plot_ly(source = ns("plot")) |>
        add_lines(data = grid, x = ~gdp_pc, y = ~value, name = "Trend",
                  line = list(color = tk$reference, width = 1.5),
                  hoverinfo = "skip", showlegend = FALSE)

      for (g in names(layers)) {
        dg <- d[d$group == g, ]
        if (!nrow(dg)) next
        L <- layers[[g]]
        p <- p |>
          add_markers(
            data = dg, x = ~gdp_pc, y = ~value, name = L$name,
            customdata = ~iso3c, text = ~country_name,
            marker = list(color = L$color, size = L$size, opacity = if (g == "context") 0.8 else 1,
                          line = list(color = tk$surface, width = 1)),
            hovertemplate = paste0(
              "<b>%{text}</b><br>GDP per capita: $%{x:,.0f}<br>",
              indicator_label(indicator()), ": %{y:.3f}<extra></extra>"
            ),
            showlegend = g != "accent"
          )
      }

      # Direct label for the selected country
      sel <- d[d$group == "accent", ]
      annotations <- if (nrow(sel)) list(list(
        x = log10(sel$gdp_pc), y = sel$value, text = paste0("<b>", sel$country_name, "</b>"),
        showarrow = TRUE, arrowcolor = tk$text2, arrowwidth = 1, ax = 0, ay = -28,
        font = list(color = tk$text, size = 12),
        bgcolor = tk$surface, borderpad = 2
      ))

      p |>
        layout(
          xaxis = list(
            type = "log", title = list(text = "GDP per capita (log scale)"),
            tickvals = c(1e3, 2.5e3, 5e3, 1e4, 2.5e4, 5e4, 1e5, 2e5),
            ticktext = c("$1k", "$2.5k", "$5k", "$10k", "$25k", "$50k", "$100k", "$200k")
          ),
          yaxis = list(title = list(text = indicator_label(indicator())),
                       range = c(-0.02, 1.02), tickformat = ".1f"),
          hovermode = "closest",
          showlegend = sc$type != "global",
          annotations = annotations
        ) |>
        style_plotly(mode()) |>
        event_register("plotly_click")
    })

    clicked <- reactiveVal(NULL)
    click_event <- reactive(suppressWarnings(event_data("plotly_click", source = ns("plot"))))
    observeEvent(click_event(), {
      iso <- click_event()$customdata
      if (length(iso) && !is.na(iso[[1]])) clicked(list(iso3c = iso[[1]], at = Sys.time()))
    })
    clicked
  })
}
