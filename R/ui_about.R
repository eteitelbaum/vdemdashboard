# About page -----------------------------------------------------------------
# One page of text in sections, at a readable width (no cards).

about_ui <- function(meta) {
  # .noWS = "outside": htmltools otherwise inserts whitespace around inline
  # tags, giving "( e_regionpol_6C )" and "rnaturalearth ."
  ext <- function(text, href) {
    tags$a(text, href = href, target = "_blank", rel = "noopener", .noWS = "outside")
  }
  var <- function(x) tags$code(x, .noWS = "outside")
  section <- function(title, ...) tags$section(class = "mb-4", h4(title), ...)

  div(
    class = "about-page mx-auto py-3",
    style = "max-width: 46rem;",

    section(
      "The V-Dem project",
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
      )
    ),

    section(
      "The indicators",
      p(
        paste0("The dashboard offers ", nrow(indicator_info), " indicators, grouped by
        topic in the menu. "),
        "Indices run from 0 to 1. Expert-coded indicators are shown on their original
        answer scale (for example 0 to 4): the measurement model's estimate translated
        back to the categories experts answered in. Each indicator's description and scale
        appear under the menu and on the Table tab."
      )
    ),

    section(
      "How to read the dashboard",
      tags$ul(
        tags$li("Blue marks the world or the region you've chosen; orange marks a selected
                country; gray is context."),
        tags$li("Regional and world averages are unweighted means of the countries with data
                in each year."),
        tags$li("Some indicators run the other way (corruption, clientelism, exclusion):
                higher scores are worse. The description under the menu says so."),
        tags$li("Map colours span each indicator's full scale, so years can be compared;
                darker is always better."),
        tags$li("The shaded band around a country's trend is V-Dem's 68% interval: where the
                true value probably lies."),
        tags$li("On the scatter plot, GDP per capita and population are on a log scale.
                Oil and resource rents are on a log(1 + x) scale, which keeps countries with
                no rents at zero. The OLS regression line is fitted on the same scale,
                across all countries.")
      )
    ),

    section(
      "Data sources",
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
                var("e_regionpol_6C"), "), via vdemlite."),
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
      p(class = "small text-body-secondary",
        paste0("Data last built ", format(meta$built, "%B %e, %Y"), "."))
    )
  )
}
