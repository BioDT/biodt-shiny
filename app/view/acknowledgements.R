box::use(
  shiny[NS, fillPage, div, p, moduleServer, tagList, tags, column, icon],
  bslib[card, card_header, card_body],
)

#' @export
mod_acknowledgements_ui <- function(id, i18n) {
  ns <- NS(id)
  tags$div(
    class = "column",
    tags$div(
      class = "col",
      card(
        id = ns("acknowledgement"),
        class = "mt-2 mx-md-3 card-shadow",
        card_header(
          tags$h2(
            i18n$translate("Acknowledgements"),
            class = "card_title"
          ),
        ),
        card_body(
          id = ns("acknowledgement"),
          tags$div(
            class = "row d-flex justify-content-between",
            tags$p(i18n$translate("This project has received funding from the European Union's Horizon Europe research and innovation programme under grant agreement No. 101057437 (BioDT project, https://doi.org/10.3030/101057437).")),
            tags$p(i18n$translate("We acknowledge the EuroHPC Joint Undertaking and CSC - IT Center for Science, Finland, for awarding this project access to the EuroHPC supercomputer LUMI, hosted by CSC – IT Center for Science and the LUMI consortium, through Development Access calls.")),
            tags$p(i18n$translate("Additionally, we wish to acknowledge CSC - IT Center for Science for Rahti and Pouta services.")),
          )
        )
      ),
      card(
        id = ns("credits"),
        class = "mt-2 mx-md-3 card-shadow",
        card_header(
          tags$h2(
            i18n$t("Credits"),
            class = "card_title"
          ),
        ),
        card_body(
          id = ns("credits"),
          tags$div(
            class = "row d-flex justify-content-between acknowledgement-card",
            tags$p(
              i18n$t("Credits to the main development contributors of the Shiny web app:")
            )
          ),
          tags$ul(
            tags$style("
            .acknowledgement-card ul li {
              margin-bottom: 10px;
              margin-left: 20px;
            }
          "),
            tags$li("Tomáš Martinovič, IT4Innovations, VSB - Technical University of Ostrava"),
            tags$li("Ondřej Salamon, IT4Innovations, VSB - Technical University of Ostrava"),
            tags$li("Kata Sara-aho, CSC - IT Center for Science"),
            tags$li("Allan Souza, University of Helsinki"),
            tags$li("Simon Rolph, UK Centre for Ecology & Hydrology"),
            tags$li("Dylan Carbone, UK Centre for Ecology & Hydrology"),
            tags$li("Zhenggang Gao, KTH Royal Institute of Technology")
          )
        ),
        tags$p(
          i18n$t("Contributors to a specific prototype Digital Twin are listed on the pDTs' page.")
        ),
        tags$div(
          tags$p(i18n$t("You can report issues for the Shiny web app on "), tags$a(
            "Github", icon("github"),
            href = "https://github.com/BioDT/biodt-shiny/issues",
            target = "_blank"
          ), ".")
        )
      ),
      card(
        id = ns("licences"),
        class = "mt-2 mx-md-3 card-shadow",
        card_header(
          tags$h2(
            i18n$translate("Software licences"),
            class = "card_title"
          ),
        ),
        card_body(
          tags$p(
            i18n$translate("The BioDT Shiny web app is open-source software released under the MIT License."), # nolint: line_length_linter.
            " ",
            tags$a(
              "BioDT/biodt-shiny", icon("github"),
              href = "https://github.com/BioDT/biodt-shiny",
              target = "_blank"
            )
          ),
          tags$p(
            i18n$translate(
              "The app bundles the following external model software, each distributed under its own licence:" # nolint: line_length_linter.
            )
          ),
          tags$ul(
            licence_item(
              "GRASSMIND grassland model (Grassland pDT)",
              "EUPL-1.2",
              "https://github.com/BioDT/uc-grassland-model"
            ),
            licence_item(
              "uc-grassland model input preparation (Grassland pDT)",
              "EUPL-1.2",
              "https://github.com/BioDT/uc-grassland"
            ),
            licence_item(
              "swifco-rs wild boar disease model, UFZ (Disease Outbreaks pDT)",
              "GPL-3.0",
              "https://git.ufz.de/ecoepi/swifco-rs"
            ),
            licence_item(
              "Docker command-line client (Honeybee pDT)",
              "Apache-2.0",
              "https://github.com/docker/cli"
            )
          ),
          tags$p(
            i18n$translate(
              "R, Python, GDAL and the other packages and libraries the app uses are distributed under their own open-source licences." # nolint: line_length_linter.
            )
          )
        )
      )
    )
  )
}

# One bundled program: its name, SPDX licence identifier (linked to the licence text) and source.
licence_item <- function(name, licence, source_url) {
  # .noWS keeps the rendered line as "name: licence, source", without stray spaces.
  tags$li(
    paste0(name, ": "),
    tags$a(
      licence,
      href = paste0("https://spdx.org/licenses/", licence, ".html"),
      target = "_blank",
      .noWS = "outside"
    ),
    ", ",
    tags$a(source_url, href = source_url, target = "_blank", .noWS = "outside")
  )
}
