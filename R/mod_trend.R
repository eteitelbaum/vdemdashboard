# Trend line chart module ----------------------------------------------------
#
# Global scope:  world average
# Region scope:  region average + world average for reference
# Country scope: country + its region's average + world average

mod_trend_ui <- function(id) {
  ns <- NS(id)
  card(
    full_screen = TRUE,
    height = 480,
    card_header(textOutput(ns("title"), inline = TRUE)),
    card_body(plotlyOutput(ns("plot"), height = "100%")),
    card_footer(
      class = "small text-body-secondary",
      "Averages are unweighted means across countries. Shaded band: the selected
      country's 68% interval (V-Dem's measurement uncertainty)."
    )
  )
}

mod_trend_server <- function(id, panel, year, indicator, scope, fixed_axis, mode) {
  moduleServer(id, function(input, output, session) {

    avg_by_year <- function(d, ind) {
      d |>
        dplyr::filter(!is.na(.data[[ind]])) |>
        dplyr::summarize(value = mean(.data[[ind]]), .by = year) |>
        dplyr::arrange(year)
    }

    # A list of series, focus first: name, colour role, data (year, value)
    series <- reactive({
      ind <- indicator(); sc <- scope()
      world <- list(name = "World average", role = "reference", data = avg_by_year(panel, ind))
      region_avg <- function(r) {
        list(name = paste(r, "average"), role = "scope",
             data = avg_by_year(panel[panel$region == r, ], ind))
      }
      switch(sc$type,
        global = list(modifyList(world, list(role = "scope"))),
        region = list(region_avg(sc$region), world),
        country = list(
          list(name = sc$name, role = "accent",
               data = panel[panel$iso3c == sc$iso3c, ] |>
                 dplyr::select(year, value = dplyr::all_of(ind),
                               low = dplyr::any_of(paste0(ind, "_codelow")),
                               high = dplyr::any_of(paste0(ind, "_codehigh"))) |>
                 dplyr::filter(!is.na(value))),
          region_avg(sc$region),
          world
        )
      )
    })

    output$title <- renderText({
      sc <- scope()
      paste0(if (sc$type == "global") "World" else sc$name, " over time")
    })

    output$plot <- renderPlotly({
      tk <- tokens(mode()); ind <- indicator(); yr <- year()
      s <- series()
      validate(need(nrow(s[[1]]$data) > 0, "No data for this selection."))

      digits <- indicator_digits(ind)
      p <- plot_ly()

      # 68% interval band behind the selected country's line
      band <- s[[1]]$data
      if (all(c("low", "high") %in% names(band)) && any(!is.na(band$low))) {
        p <- p |>
          add_ribbons(
            data = band, x = ~year, ymin = ~low, ymax = ~high,
            name = "68% interval", showlegend = FALSE, hoverinfo = "skip",
            fillcolor = grDevices::adjustcolor(tk[[s[[1]]$role]], alpha.f = 0.18),
            line = list(width = 0)
          )
      }
      # Draw references first so the focus series sits on top
      for (x in rev(s)) {
        focus <- identical(x, s[[1]])
        p <- p |>
          add_trace(
            data = x$data, x = ~year, y = ~value,
            type = "scatter", mode = "lines", name = x$name,
            line = list(color = tk[[x$role]], width = if (focus) 2.5 else 1.5),
            hovertemplate = paste0("%{y:.", digits + 1, "f}")
          )
      }

      # Marker for the selected year on the focus series
      focus_pt <- s[[1]]$data[s[[1]]$data$year == yr, ]
      if (nrow(focus_pt)) {
        p <- p |>
          add_trace(
            data = focus_pt, x = ~year, y = ~value,
            type = "scatter", mode = "markers", showlegend = FALSE, hoverinfo = "skip",
            marker = list(color = tk[[s[[1]]$role]], size = 10,
                          line = list(color = tk$surface, width = 2))
          )
      }

      yaxis <- list(title = list(text = indicator_label(ind)),
                    tickformat = paste0(".", digits, "f"))
      if (isTRUE(fixed_axis())) {
        r <- indicator_range(ind)
        yaxis$range <- r + c(-0.02, 0.02) * diff(r)
      }

      p |>
        layout(
          xaxis = list(title = "", dtick = 5, showspikes = FALSE),
          yaxis = yaxis,
          hovermode = "x unified",
          showlegend = length(s) > 1,
          legend = list(traceorder = "reversed"),
          shapes = list(list(
            type = "line", x0 = yr, x1 = yr, yref = "paper", y0 = 0, y1 = 1,
            line = list(color = tk$text2, width = 1)
          ))
        ) |>
        style_plotly(mode())
    })
  })
}
