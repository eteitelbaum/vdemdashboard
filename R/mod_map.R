# Choropleth map module ------------------------------------------------------
#
# The map is drawn once (and again only when light/dark mode changes). Year and
# indicator changes restyle the existing polygons through a small JS method,
# so the geometry is never resent and the user's zoom/pan is preserved.

# Registers LeafletWidget.methods.setShapeStyle(ids, fills, labels)
set_shape_style_js <- "
function(el, x) {
  if (LeafletWidget.methods.setShapeStyle) return;
  LeafletWidget.methods.setShapeStyle = function(ids, fills, labels) {
    var map = this;
    ids = [].concat(ids); fills = [].concat(fills); labels = [].concat(labels);
    ids.forEach(function(id, i) {
      var layer = map.layerManager.getLayer('shape', id);
      if (!layer) return;
      layer.setStyle({ fillColor: fills[i] });
      if (layer.getTooltip && layer.getTooltip()) layer.setTooltipContent(labels[i]);
    });
  };
}
"

mod_map_ui <- function(id) {
  ns <- NS(id)
  card(
    full_screen = TRUE,
    height = 480,
    card_header(textOutput(ns("title"), inline = TRUE)),
    card_body(padding = 0, leafletOutput(ns("map"), height = "100%")),
    card_footer(
      class = "small text-body-secondary",
      "Click a country to see its trend. Gray = no V-Dem data."
    )
  )
}

# Returns a reactive: list(iso3c, at) for the last clicked country (or NULL)
mod_map_server <- function(id, countries, panel, year, indicator, scope, mode) {
  moduleServer(id, function(input, output, session) {

    output$title <- renderText(paste0(indicator_label(indicator()), ", ", year()))

    # Colours span the indicator's full range (fixed, so years compare), and the
    # better end is always dark: the ramp flips where higher is worse
    ind_ramp <- function(ind, md) {
      r <- tokens(md)$ramp
      if (indicator_worse(ind)) rev(r) else r
    }

    # Fill colours + tooltip labels for every polygon, for a year/indicator/mode
    map_style <- function(yr, ind, md) {
      tk <- tokens(md)
      vals <- panel[panel$year == yr, c("iso3c", "country_name", ind)]
      m <- match(countries$iso3c, vals$iso3c)
      value <- vals[[ind]][m]
      name <- dplyr::coalesce(vals$country_name[m], countries$ne_name)
      pal <- colorNumeric(ind_ramp(ind, md), domain = indicator_range(ind), na.color = tk$na)
      list(
        fill = pal(value),
        label = sprintf(
          "<strong>%s</strong><br/>%s: %s",
          htmltools::htmlEscape(name), indicator_label(ind),
          fmt_score(value, indicator_digits(ind) + 1)
        )
      )
    }

    add_legend <- function(map, ind, md) {
      tk <- tokens(md)
      # Reverse palette + labels so high values sit at the top of the legend
      pal_rev <- colorNumeric(rev(ind_ramp(ind, md)), domain = indicator_range(ind),
                              na.color = tk$na)
      title <- indicator_label(ind)
      if (indicator_worse(ind)) title <- paste0(title, "<br/><small>higher is worse</small>")
      map |>
        addLegend(
          position = "bottomleft", pal = pal_rev, values = indicator_range(ind),
          title = title, opacity = 1, layerId = "legend",
          labFormat = labelFormat(transform = function(x) sort(x, decreasing = TRUE))
        )
    }

    add_selection <- function(map, sc, md) {
      map <- map |> clearGroup("selection")
      if (sc$type != "country") return(map)
      sel <- countries[countries$iso3c == sc$iso3c, ]
      map |>
        addPolygons(
          data = sel, group = "selection", fill = FALSE,
          color = tokens(md)$accent, weight = 3, opacity = 1,
          options = pathOptions(interactive = FALSE)
        )
    }

    output$map <- renderLeaflet({
      md <- mode()
      # Year/indicator/selection are isolated: they update via the proxy below
      yr <- isolate(year()); ind <- isolate(indicator()); sc <- isolate(scope())
      tk <- tokens(md)
      st <- map_style(yr, ind, md)

      leaflet(
        countries,
        options = leafletOptions(
          minZoom = 1, zoomSnap = 0.25, worldCopyJump = TRUE,
          maxBounds = list(c(-85, -200), c(85, 200))
        )
      ) |>
        fitBounds(-150, -50, 170, 72) |>
        addPolygons(
          layerId = ~map_id,
          fillColor = st$fill, fillOpacity = 0.9,
          color = tk$border, weight = 0.6, opacity = 1,
          label = lapply(st$label, htmltools::HTML),
          labelOptions = labelOptions(textsize = "13px", direction = "auto"),
          highlightOptions = highlightOptions(weight = 2, bringToFront = TRUE)
        ) |>
        add_legend(ind, md) |>
        add_selection(sc, md) |>
        htmlwidgets::onRender(set_shape_style_js)
    })

    # Restyle in place when the year or indicator changes
    observeEvent(list(year(), indicator()), ignoreInit = TRUE, {
      md <- isolate(mode())
      st <- map_style(year(), indicator(), md)
      proxy <- leafletProxy("map")
      invokeMethod(proxy, NULL, "setShapeStyle", countries$map_id, st$fill, st$label)
      add_legend(proxy, indicator(), md)
    })

    observeEvent(scope(), ignoreInit = TRUE, {
      add_selection(leafletProxy("map"), scope(), isolate(mode()))
    })

    clicked <- reactiveVal(NULL)
    observeEvent(input$map_shape_click, {
      map_id <- input$map_shape_click$id
      iso <- countries$iso3c[match(map_id, countries$map_id)]
      if (!is.na(iso) && iso %in% panel$iso3c) {
        # Timestamp so re-clicking the same country still fires downstream
        clicked(list(iso3c = iso, at = Sys.time()))
      } else {
        nm <- countries$ne_name[match(map_id, countries$map_id)]
        showNotification(paste("V-Dem does not cover", nm), type = "message", duration = 3)
      }
    })
    clicked
  })
}
