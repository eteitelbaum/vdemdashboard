# About page -----------------------------------------------------------------

about_ui <- function(meta) {
  # .noWS = "outside": htmltools otherwise inserts whitespace around inline
  # tags, giving "( e_regionpol_6C )" and "rnaturalearth ."
  ext <- function(text, href) {
    tags$a(text, href = href, target = "_blank", rel = "noopener", .noWS = "outside")
  }
  var <- function(x) tags$code(x, .noWS = "outside")

  definitions <- lapply(seq_len(nrow(indicator_info)), function(i) {
    accordion_panel(
      title = indicator_info$label[i],
      p(indicator_info$description[i]),
      p(class = "small text-body-secondary mb-0", "Variable: ", var(indicator_info$id[i]))
    )
  })

  layout_columns(
    col_widths = breakpoints(sm = 12, lg = c(7, 5)),
    fill = FALSE,
    card(
      card_header("The V-Dem project"),
      p(
        "The ", ext("Varieties of Democracy (V-Dem)", "https://www.v-dem.net/"),
        " project measures democracy as a multidimensional concept, going beyond whether
        elections are held. It distinguishes five high-level principles of democracy
        (electoral, liberal, participatory, deliberative and egalitarian) and measures
        each through many components, from free and fair elections to judicial
        independence and media freedom."
      ),
      p(
        "Most V-Dem indicators are coded by a global network of country experts. A Bayesian
        item-response theory measurement model aggregates their ratings, adjusting for
        differences in how experts apply the scales and for their varying reliability.
        All indices shown here range from 0 to 1."
      ),
      h5(class = "mt-3", "Indicator definitions"),
      do.call(accordion, c(definitions, list(open = FALSE)))
    ),
    div(
      card(
        card_header("Data sources"),
        tags$dl(
          class = "about-sources",
          tags$dt("Democracy indicators"),
          tags$dd(
            paste0("V-Dem Country-Year dataset, version ", meta$vdem_version,
                   " (", meta$first_year, "–", meta$last_year, "), via the "),
            ext("vdemdata", "https://github.com/vdeminstitute/vdemdata"), " R package."
          ),
          tags$dt("Regions"),
          tags$dd("V-Dem's politico-geographic six-region classification (",
                  var("e_regionpol_6C"), ")."),
          tags$dt("GDP per capita"),
          tags$dd(
            "World Bank World Development Indicators, GDP per capita, PPP (constant international $), ",
            var("NY.GDP.PCAP.PP.KD"), ", via the ",
            ext("WDI", "https://vincentarelbundock.github.io/WDI/"),
            " R package. Years without a World Bank estimate are left blank."
          ),
          tags$dt("Borders"),
          tags$dd(
            ext("Natural Earth", "https://www.naturalearthdata.com/"),
            " 1:50m country boundaries, via ",
            ext("rnaturalearth", "https://docs.ropensci.org/rnaturalearth/"),
            ". Current borders are used for all years."
          )
        ),
        p(class = "small text-body-secondary mb-0",
          paste0("Data last built ", format(meta$built, "%B %e, %Y"), "."))
      ),
      card(
        card_header("How to read the dashboard"),
        tags$ul(
          class = "mb-0",
          tags$li("Blue marks the world or the region you've chosen; orange marks a selected country; gray is context."),
          tags$li("Regional and world averages are unweighted means of the countries with data in each year."),
          tags$li("Clientelism and Corruption run the other way: higher scores mean more clientelism or corruption."),
          tags$li("Map colours use a fixed 0–1 scale, so they can be compared across years.")
        )
      )
    )
  )
}
