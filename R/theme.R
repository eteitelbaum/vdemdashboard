# Theme & chart tokens -------------------------------------------------------

app_theme <- bslib::bs_theme(
  version = 5,
  preset = "shiny",
  primary = "#1b64be",
  base_font = bslib::font_google("Inter", local = FALSE),
  heading_font = bslib::font_google("Source Serif 4", local = FALSE)
) |>
  bslib::bs_add_rules("
    /* No basemap tiles: country polygons cover the land, CSS paints the ocean */
    .leaflet-container { background: #f5f7f9; font-family: inherit; }
    [data-bs-theme='dark'] .leaflet-container { background: #121417; }
    [data-bs-theme='dark'] .leaflet-container .info.legend,
    [data-bs-theme='dark'] .leaflet-tooltip {
      background: #2b2e33; color: #efefef; border-color: #444;
    }
    [data-bs-theme='dark'] .leaflet-bar a {
      background: #2b2e33; color: #efefef; border-color: #444;
    }
    [data-bs-theme='dark'] .leaflet-container .info.legend * { color: #efefef; fill: #efefef; }
    .about-sources dt { font-weight: 600; }
    .bslib-value-box .value-box-title { font-weight: 600; }
  ")

# Colour roles for charts, selected separately for light and dark mode.
#   scope   = the region/world currently in focus (blue)
#   accent  = the selected country (orange)
#   context = everything outside the focus (gray)
# The scope/accent pair is validated for colour-vision deficiency in both modes.
viz_tokens <- list(
  light = list(
    surface = "#ffffff", text = "#191919", text2 = "#666666",
    grid = "#e6e6e6", scope = "#257de0", accent = "#f47230",
    context = "#bdbdbd", reference = "#8a8a8a",
    ramp = c("#cce3fd", "#9dc8f7", "#6aabf1", "#338ced", "#2370cd", "#1757ac", "#0e3d7e"),
    na = "#cfcfcf", border = "#ffffff"
  ),
  dark = list(
    surface = "#1d1f21", text = "#efefef", text2 = "#9c9c9c",
    grid = "#333333", scope = "#338ced", accent = "#e76624",
    context = "#4d4d4d", reference = "#9c9c9c",
    # Dark mode: low values recede into the dark surface, high values glow
    ramp = c("#0e3d7e", "#1757ac", "#2370cd", "#338ced", "#6aabf1", "#9dc8f7", "#cce3fd"),
    na = "#45484d", border = "#1d1f21"
  )
)

tokens <- function(mode) viz_tokens[[if (identical(mode, "dark")) "dark" else "light"]]

# Shared plotly styling: transparent background, recessive grid, theme text.
style_plotly <- function(p, mode) {
  tk <- tokens(mode)
  axis <- list(
    gridcolor = tk$grid, zerolinecolor = tk$grid, linecolor = tk$grid,
    tickfont = list(color = tk$text2), title = list(font = list(color = tk$text2))
  )
  p |>
    plotly::layout(
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor = "rgba(0,0,0,0)",
      font = list(family = "Inter, system-ui, sans-serif", size = 12, color = tk$text2),
      xaxis = axis,
      yaxis = axis,
      hoverlabel = list(
        bgcolor = tk$surface, bordercolor = tk$grid,
        font = list(color = tk$text, family = "Inter, system-ui, sans-serif")
      ),
      legend = list(
        orientation = "h", x = 0, xanchor = "left", y = 1.02, yanchor = "bottom",
        font = list(color = tk$text), bgcolor = "rgba(0,0,0,0)"
      ),
      margin = list(l = 8, r = 16, t = 8, b = 8)
    ) |>
    plotly::config(
      displaylogo = FALSE,
      modeBarButtonsToRemove = c(
        "zoomIn2d", "zoomOut2d", "autoScale2d", "lasso2d", "select2d",
        "zoom2d", "pan2d", "hoverClosestCartesian", "hoverCompareCartesian"
      ),
      toImageButtonOptions = list(format = "png", scale = 2)
    )
}
