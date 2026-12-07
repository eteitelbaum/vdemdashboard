# About page -----------------------------------------------------------------

about_ui <- function(meta) {
  # .noWS = "outside": htmltools otherwise inserts whitespace around inline
  # tags, giving "( e_regionpol_6C )" and "rnaturalearth ."
  ext <- function(text, href) {
    tags$a(text, href = href, target = "_blank", rel = "noopener", .noWS = "outside")
  }
  var <- function(x) tags$code(x, .noWS = "outside")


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
        differences in how experts apply the scales and for their varying reliability."
      ),
      p(
        paste0("The dashboard offers ", nrow(indicator_info), " indicators, grouped by topic. "),
        "Indices run from 0 to 1. Expert-coded indicators are shown on their original
        answer scale (for example 0 to 4): the measurement model's estimate translated
        back to the categories experts answered in. Each indicator's description and scale
        appear under the menu and on the Table tab."
      )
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
            ext("vdemlite", "https://cran.r-project.org/package=vdemlite"),
            " R package (one ", var("fetchdem()"), " call on the dashboard's indicator list)."
          ),
          tags$dt("Regions"),
          tags$dd("V-Dem's politico-geographic six-region classification (",
                  var("e_regionpol_6C"), ")."),
          tags$dt("Comparison variables"),
          tags$dd(
            "World Bank World Development Indicators, via the ",
            ext("WDI", "https://vincentarelbundock.github.io/WDI/"),
            " R package: GDP per capita (PPP), population, oil and total natural resource
            rents (% of GDP, to 2021), life expectancy, urban population, and female labour
            force participation (ILO estimate). Years without a World Bank estimate are left
            blank; series that end earlier are shown for their latest year."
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
          tags$li("Some indicators run the other way (corruption, clientelism, exclusion): higher scores are worse. The menu's description says so."),
          tags$li("Map colours span each indicator's full scale, so years can be compared; darker is always better."),
          tags$li("The shaded band around a country's trend is V-Dem's 68% interval: where the true value probably lies.")
        )
      )
    )
  )
}
