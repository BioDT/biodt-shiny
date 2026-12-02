box::use(
  shiny[NS, tags, icon],
  bslib[card, card_header, card_body],
)

#' Step-by-step usage guide for the Disease Outbreaks app
#' @export
disease_guide_ui <- function(id, i18n) {
  ns <- NS(id)
  card(
    id = ns("guide"),
    class = "mb-3 card-shadow",
    card_header(
      tags$h2(
        i18n$translate("Instructions"),
        class = "card_title"
      )
    ),
    card_body(
      tags$ol(
        class = "disease-guide mb-0",
        guide_step(
          "file-arrow-up",
          i18n$translate("Use the preloaded example map, or upload your own GeoTIFF file with the Browse... button.") # nolint: line_length_linter.
        ),
        guide_step(
          "vector-square",
          i18n$translate("Select the simulation area: click the rectangle tool on the map and drag a rectangle.") # nolint: line_length_linter.
        ),
        guide_step(
          "location-dot",
          i18n$translate("Mark the release point: click the marker tool and click the place where the infection starts.") # nolint: line_length_linter.
        ),
        guide_step(
          "draw-polygon",
          i18n$translate("Fence the area: click the polygon tool, click each corner of the fence and finish by clicking the first corner again.") # nolint: line_length_linter.
        ),
        guide_step(
          "play",
          i18n$translate("Click Run model. The button becomes active once the area, release point and fence are set.") # nolint: line_length_linter.
        ),
        guide_step(
          "sliders",
          i18n$translate("When the model has finished, move the time step slider to see susceptible, infected and resistant wild boar on the map and the secondary infections chart below it.") # nolint: line_length_linter.
        )
      ),
      tags$p(
        class = "mt-2 mb-0 small",
        icon("circle-info", class = "fa-fw"),
        i18n$translate("To change the area, release point or fence, draw it again. The new shape replaces the old one.") # nolint: line_length_linter.
      )
    )
  )
}

guide_step <- function(icon_name, text) {
  tags$li(
    class = "mb-2",
    tags$div(
      class = "d-flex align-items-baseline",
      tags$span(
        class = "text-primary me-2 flex-shrink-0",
        icon(icon_name, class = "fa-fw")
      ),
      tags$span(text)
    )
  )
}
