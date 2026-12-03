box::use(
  shiny[NS, tags, icon],
  bslib[card, card_header, card_body],
  htmltools[htmlDependency, attachDependencies],
)

#' Step-by-step usage guide for the Disease Outbreaks app
#' @export
disease_guide_ui <- function(id, i18n) {
  ns <- NS(id)
  body_id <- ns("guide_body")
  guide <- card(
    id = ns("guide"),
    class = "mb-3 card-shadow",
    card_header(
      tags$style(
        ".disease-guide-chevron { transition: transform 0.2s; }
        .disease-guide-toggle.collapsed .disease-guide-chevron { transform: rotate(180deg); }"
      ),
      tags$h2(
        class = "card_title flex-grow-1",
        # Bootstrap collapse: the card starts open, clicking the header hides the steps
        tags$button(
          type = "button",
          class = paste(
            "btn p-0 border-0 w-100 d-flex align-items-center justify-content-between",
            "disease-guide-toggle"
          ),
          style = "font-size: inherit; color: inherit;",
          `data-bs-toggle` = "collapse",
          `data-bs-target` = paste0("#", body_id),
          `aria-expanded` = "true",
          `aria-controls` = body_id,
          tags$span(i18n$translate("Instructions")),
          tags$span(class = "disease-guide-chevron", icon("chevron-up"))
        )
      )
    ),
    card_body(
      id = body_id,
      class = "collapse show",
      tags$ol(
        class = "disease-guide list-unstyled mb-0",
        guide_step(
          1,
          fa_icon("file-arrow-up"),
          i18n$translate("Use the preloaded example map, or upload your own GeoTIFF file with the Browse... button.") # nolint: line_length_linter.
        ),
        guide_step(
          2,
          draw_tool_icon("rectangle", "Draw a rectangle"),
          i18n$translate("Select the simulation area: click the rectangle tool on the map and drag a rectangle.") # nolint: line_length_linter.
        ),
        guide_step(
          3,
          draw_tool_icon("marker", "Draw a marker"),
          i18n$translate("Mark the release point: click the marker tool and click the place where the infection starts.") # nolint: line_length_linter.
        ),
        guide_step(
          4,
          draw_tool_icon("polygon", "Draw a polygon"),
          i18n$translate("Fence the area: click the polygon tool, click each corner of the fence and finish by clicking the first corner again.") # nolint: line_length_linter.
        ),
        guide_step(
          5,
          fa_icon("play"),
          i18n$translate("Click Run model. The button becomes active once the area, release point and fence are set.") # nolint: line_length_linter.
        ),
        guide_step(
          6,
          fa_icon("sliders"),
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
  attachDependencies(guide, draw_icons_dependency(), append = TRUE)
}

guide_step <- function(number, marker, text) {
  tags$li(
    class = "mb-2 d-flex align-items-center",
    tags$span(class = "flex-shrink-0 text-end me-2", style = "width: 1.5em;", paste0(number, ".")),
    tags$span(
      class = "d-inline-flex justify-content-center flex-shrink-0 me-2",
      style = "width: 30px;",
      marker
    ),
    tags$span(text)
  )
}

fa_icon <- function(name) {
  tags$span(class = "text-primary", icon(name, class = "fa-fw"))
}

# A copy of a leaflet.draw toolbar button (same sprite and classes as on the
# map), shown as a static picture so users recognise the tool to click.
draw_tool_icon <- function(tool, label) {
  tags$span(
    class = "leaflet-draw-toolbar leaflet-bar d-inline-block m-0",
    role = "img",
    `aria-label` = label,
    title = label,
    tags$a(
      class = paste0("leaflet-draw-draw-", tool),
      style = "pointer-events: none;",
      `aria-hidden` = "true"
    )
  )
}

# The toolbar stylesheet from leaflet.extras, so the icons render even before
# the map has added its draw toolbar. Uses its own name: reusing "lfx-draw"
# would make Shiny skip the toolbar's JavaScript later.
draw_icons_dependency <- function() {
  htmlDependency(
    name = "disease-guide-draw-icons",
    version = "1.0.4",
    src = "htmlwidgets/build/lfx-draw",
    package = "leaflet.extras",
    stylesheet = "lfx-draw-prod.css"
  )
}
