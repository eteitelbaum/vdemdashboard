# Indicator vs. a comparison variable: scatter module ------------------------
#
# The card header's "Democracy and…" menu picks the x variable (World Bank:
# GDP, population, resource rents, life expectancy, urbanization, women's
# labour force participation). Only usable pairs are plotted. The scope is
# emphasised in blue (the whole world, or one region), everything else recedes
# to gray, and a selected country is drawn in orange with a direct label.
#
# Each x variable has a scale (compare$scale):
#   linear  plain axis
#   log     plotly's log axis; countries at or below zero are left out
#   log1p   log(1 + x) on a plain axis, ticks relabelled in the original units;
#           for rents, where many countries are exactly zero
# The trend line is an OLS fit on the same scale, so it draws straight.

# x on the scale the trend is fitted on, and where plotly places it
x_model <- function(v, scale) switch(scale, log = log(v), log1p = log1p(v), v)
x_plot  <- function(v, scale) if (scale == "log1p") log1p(v) else v

x_hover <- function(v, id, scale) {
  if (id == "gdp_pc") return(paste0("$", formatC(v, format = "f", digits = 0, big.mark = ",")))
  if (id == "population") return(formatC(v, format = "f", digits = 0, big.mark = ","))
  # Rents: two decimals, so a sliver of oil is not shown as 0.0
  formatC(v, format = "f", digits = if (scale == "log1p") 2 else 1)
}

# Use the actual plot sample, including the comparison year's coverage and
# scale restrictions. A missing indicator is outside the denominator.
scatter_footer <- function(panel, ind, year, x, plotted) {
  eligible <- panel[panel$year == year & !is.na(panel[[ind]]), c("iso3c", "country_name")]
  omitted <- eligible$country_name[!eligible$iso3c %in% plotted$iso3c]
  paste0(
    x$label, if (x$year != year) paste0(" (", x$year, ", the latest year)"),
    ". Source: ", x$source, ". ",
    nrow(plotted), " of ", nrow(eligible), " countries with indicator data included.",
    if (nrow(plotted) >= 3) paste0(
      " OLS regression line",
      switch(x$scale, log = " on log(x)", log1p = " on log(1 + x)", ""), "."
    ),
    if (length(omitted)) paste0(" Excluded for this comparison: ",
                                paste(sort(omitted), collapse = ", "), ".")
  )
}

mod_scatter_ui <- function(id, compare) {
  ns <- NS(id)
  choices <- lapply(split(compare, factor(compare$group, unique(compare$group))),
                    function(d) setNames(d$id, d$label))
  card(
    full_screen = TRUE,
    height = 480,
    card_header(
      class = "d-flex flex-wrap justify-content-between align-items-center gap-2",
      textOutput(ns("title"), inline = TRUE),
      div(
        class = "d-flex align-items-center gap-2 small",
        tags$span("Democracy and…", class = "text-nowrap"),
        div(style = "min-width: 15rem; margin-bottom: -1rem;",
            selectInput(ns("x"), NULL, choices = choices, selected = "gdp_pc",
                        width = "100%"))
      )
    ),
    card_body(plotlyOutput(ns("plot"), height = "100%")),
    card_footer(class = "small text-body-secondary", textOutput(ns("footer"), inline = TRUE))
  )
}

mod_scatter_server <- function(id, panel, compare, year, indicator, scope, mode) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    xvar <- reactive({
      x <- compare[compare$id == req(input$x), ]
      # Series that end before the chosen year (resource rents end in 2021)
      # use their last year, and say so
      x$year <- min(year(), x$last_year)
      x
    })

    points <- reactive({
      ind <- indicator(); sc <- scope(); x <- xvar()
      d <- panel[panel$year == year() & !is.na(panel[[ind]]), c("iso3c", "country_name", "region", ind)]
      xv <- panel[panel$year == x$year, c("iso3c", x$id)]
      names(xv)[2] <- "x"
      d <- merge(d, xv, by = "iso3c")
      d <- d[!is.na(d$x) & (x$scale != "log" | d$x > 0), ]
      d$value <- d[[ind]]
      d$group <- if (sc$type == "global") rep("scope", nrow(d)) else
        ifelse(d$region == sc$region, "scope", "context")
      d$group[d$iso3c == (sc$iso3c %||% "")] <- "accent"
      d
    })

    output$title <- renderText(paste0(indicator_label(indicator()), ", ", year()))

    output$footer <- renderText({
      scatter_footer(panel, indicator(), year(), xvar(), points())
    })

    output$plot <- renderPlotly({
      tk <- tokens(mode()); d <- points(); sc <- scope(); x <- xvar(); ind <- indicator()
      validate(need(nrow(d) >= 3, "Not enough data for this year."))
      digits <- indicator_digits(ind)

      scope_name <- if (sc$type == "global") "All countries" else sc$region
      layers <- list(
        context = list(name = "Other regions", color = tk$context, size = 7),
        scope   = list(name = scope_name, color = tk$scope, size = 8),
        accent  = list(name = sc$name, color = tk$accent, size = 13)
      )

      # Trend line fitted across all countries
      d$xm <- x_model(d$x, x$scale)
      fit <- lm(value ~ xm, data = d)
      grid <- data.frame(xm = seq(min(d$xm), max(d$xm), length.out = 60))
      grid$value <- predict(fit, grid)
      # Back to plot coordinates: plotly's log axis takes raw values
      grid$x <- if (x$scale == "log") exp(grid$xm) else grid$xm

      d$xp <- x_plot(d$x, x$scale)
      d$x_txt <- x_hover(d$x, x$id, x$scale)

      p <- plot_ly(source = ns("plot")) |>
        add_lines(data = grid, x = ~x, y = ~value, name = "Trend",
                  line = list(color = tk$reference, width = 1.5),
                  hoverinfo = "skip", showlegend = FALSE)

      for (g in names(layers)) {
        dg <- d[d$group == g, ]
        if (!nrow(dg)) next
        L <- layers[[g]]
        p <- p |>
          add_markers(
            data = dg, x = ~xp, y = ~value, name = L$name,
            customdata = ~iso3c, text = ~country_name, hovertext = ~x_txt,
            marker = list(color = L$color, size = L$size, opacity = if (g == "context") 0.8 else 1,
                          line = list(color = tk$surface, width = 1)),
            hovertemplate = paste0(
              "<b>%{text}</b><br>", x$label, ": %{hovertext}<br>",
              indicator_label(ind), ": %{y:.", digits + 1, "f}<extra></extra>"
            ),
            showlegend = g != "accent"
          )
      }

      # Direct label for the selected country
      sel <- d[d$group == "accent", ]
      annotations <- if (nrow(sel)) list(list(
        # plotly places annotations on a log axis in log10 units
        x = if (x$scale == "log") log10(sel$x) else sel$xp, y = sel$value,
        text = paste0("<b>", sel$country_name, "</b>"),
        showarrow = TRUE, arrowcolor = tk$text2, arrowwidth = 1, ax = 0, ay = -28,
        font = list(color = tk$text, size = 12),
        bgcolor = tk$surface, borderpad = 2
      ))

      xaxis <- list(title = list(text = paste0(
        x$label, switch(x$scale, log = ", log scale", log1p = ", log(1 + x) scale", "")
      )))
      if (x$scale == "log") xaxis$type <- "log"
      if (x$scale == "log1p") {
        ticks <- c(0, 1, 2, 5, 10, 20, 50)
        xaxis$tickvals <- log1p(ticks)
        xaxis$ticktext <- as.character(ticks)
      }
      if (x$id == "gdp_pc") {
        xaxis$tickvals <- c(1e3, 2.5e3, 5e3, 1e4, 2.5e4, 5e4, 1e5, 2e5)
        xaxis$ticktext <- c("$1k", "$2.5k", "$5k", "$10k", "$25k", "$50k", "$100k", "$200k")
      }
      r <- indicator_range(ind)

      p |>
        layout(
          xaxis = xaxis,
          yaxis = list(title = list(text = indicator_label(ind)),
                       range = r + c(-0.02, 0.02) * diff(r),
                       tickformat = paste0(".", digits, "f")),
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
