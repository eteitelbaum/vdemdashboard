# Data table module ----------------------------------------------------------
# A sortable table of the current view, plus a CSV download.

mod_table_ui <- function(id) {
  ns <- NS(id)
  card(
    full_screen = TRUE,
    fill = FALSE,
    card_header(
      class = "d-flex justify-content-between align-items-center",
      textOutput(ns("title"), inline = TRUE),
      downloadButton(ns("download"), "Download CSV", class = "btn-sm btn-outline-primary")
    ),
    card_body(
      fillable = FALSE,
      uiOutput(ns("about"), class = "small mb-2"),
      DT::DTOutput(ns("table"))
    )
  )
}

mod_table_server <- function(id, panel, year, indicator, scope) {
  moduleServer(id, function(input, output, session) {

    base_year <- reactive(max(min(panel$year), year() - 10))

    table_data <- reactive({
      ind <- indicator(); sc <- scope(); yr <- year(); by <- base_year()
      d <- panel
      if (sc$type != "global") d <- d[d$region == sc$region, ]
      now <- d[d$year == yr, c("country_name", "region", ind, "gdp_pc", "iso3c")]
      names(now)[3] <- "value"
      # A few indices come without bounds (e.g. electoral integrity)
      bound <- function(x) if (x %in% names(d)) d[[x]][d$year == yr] else NA_real_
      now$low <- bound(paste0(ind, "_codelow")); now$high <- bound(paste0(ind, "_codehigh"))
      then <- d[d$year == by, c("iso3c", ind)]
      names(then)[2] <- "then"
      dplyr::left_join(now, then, by = "iso3c") |>
        dplyr::transmute(
          Country = country_name, Region = region,
          Score = round(value, 3),
          `Lower bound (68%)` = round(low, 3),
          `Upper bound (68%)` = round(high, 3),
          Change = round(value - then, 3),
          `GDP per capita` = round(gdp_pc)
        ) |>
        dplyr::arrange(dplyr::desc(Score))
    })

    output$title <- renderText({
      sc <- scope()
      paste0(indicator_label(indicator()), ", ", year(),
             if (sc$type != "global") paste0(" · ", sc$region) else "")
    })

    # The indicator's documentation, so a downloaded CSV can be understood
    output$about <- renderUI({
      ind <- indicator(); i <- match(ind, indicator_info$id)
      tagList(
        p(class = "mb-1", tags$strong(indicator_label(ind)), " (V-Dem variable ",
          tags$code(indicator_info$fetch_tag[i], .noWS = "outside"), "): ",
          indicator_info$description[i]),
        p(class = "mb-0 text-body-secondary",
          indicator_scale_text(ind), ". The bounds are V-Dem's 68% interval ",
          "(the measurement model's uncertainty), not a 95% confidence interval. ",
          "Change: since ", base_year(), ".")
      )
    })

    output$table <- DT::renderDT({
      d <- table_data()
      names(d)[6] <- paste("Change since", base_year())
      DT::datatable(
        d, rownames = FALSE, style = "auto", selection = "none", fillContainer = FALSE,
        options = list(pageLength = 25, order = list(list(2, "desc")),
                       language = list(search = "Filter:"))
      ) |>
        DT::formatCurrency("GDP per capita", digits = 0) |>
        DT::formatRound(3:6, digits = 3)
    })

    output$download <- downloadHandler(
      filename = function() paste0("vdem_v", meta$vdem_version, "_", indicator(), "_", year(), ".csv"),
      content = function(file) utils::write.csv(table_data(), file, row.names = FALSE)
    )
  })
}
