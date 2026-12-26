box::use(
  shiny[tagList, tags],
)
box::use(
  .. / .. / logic / ces / sdm_data[model_reliability],
)

#' Species maps offered in the map layers panels: label and layer of the SDM raster
#' @export
species_layers <- c(
  "None" = "none",
  "Likely occurrence" = "constrained",
  "Suitable places without nearby records" = "suitable_unrecorded"
)

# Explanations in the UI; keys in translations.json
#' @export
unrecorded_help <- paste(
  "For the selected species, this shows where conditions suit it away from known records.",
  "Values drop to zero within 5 km of a record."
)
#' @export
reliability_help <- paste(
  "Model reliability shows how well a model tells places with the species from places without it:",
  "0.5 is no better than chance, 1 is perfect.",
  "Low: below 0.7, fair: 0.7 to 0.8, good: 0.8 or more."
)

#' Accuracy and class of a species model, such as "0.64 (Low)"
#'
#' The number comes first so that tables sort by it.
#' @export
reliability_label <- function(auc, i18n) {
  if (is.na(auc)) "–" else sprintf("%.2f (%s)", auc, i18n$t(model_reliability(auc)))
}

#' Explanation of the map of suitable places
#' @export
unrecorded_note <- function(i18n) {
  tags$p(
    class = "text-muted small",
    tags$strong(i18n$t("Suitable places without nearby records")), tags$br(),
    i18n$t(unrecorded_help)
  )
}

#' Reliability and source of the records for each selected species
#' @param species Data frame with `name`, `auc` and `gbif_doi`.
#' @return UI, or `NULL` when no species is selected.
#' @export
species_reliability <- function(species, i18n) {
  if (!nrow(species)) {
    return(NULL)
  }
  items <- lapply(seq_len(nrow(species)), function(i) {
    doi <- species$gbif_doi[[i]]
    tags$li(
      paste0(species$name[[i]], ": ", reliability_label(species$auc[[i]], i18n)),
      if (!is.na(doi)) {
        tagList(" ", tags$a(href = paste0("https://doi.org/", doi), target = "_blank", "GBIF"))
      }
    )
  })
  tagList(
    tags$h5(i18n$t("Model reliability"), class = "mt-3"),
    tags$ul(style = "max-height: 200px; overflow-y: auto;", items),
    tags$p(i18n$t(reliability_help), class = "text-muted small")
  )
}
