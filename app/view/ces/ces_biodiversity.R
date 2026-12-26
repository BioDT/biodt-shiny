box::use(
  shiny[
    moduleServer,
    NS,
    tagList,
    radioButtons,
    fluidRow,
    column,
    textOutput,
    observeEvent,
    reactive,
    reactiveVal,
    renderText,
    observe,
    req,
    HTML,
    p,
    tags,
    showNotification
  ],
  leaflet[
    leafletOutput,
    renderLeaflet,
    leafletProxy,
    addTiles,
    addLayersControl,
    addRasterImage,
    hideGroup,
    layersControlOptions,
    setView,
    leaflet,
    clearGroup,
    showGroup,
    addProviderTiles,
    providers,
    providerTileOptions,
    tileOptions
  ],
  DT[renderDT, DTOutput],
  dplyr[mutate, select, arrange, inner_join, desc, rename_with],
  terra[ifel],
  utils[read.csv],
  bslib[card, nav_select, card_title, card_body],
  waiter[Waiter],
  app / logic / waiter[waiter_text],
  config,
)

box::use(
  app / logic / ces / sdm_data[
    load_hotspots,
    load_sdm_index,
    read_species_raster,
    species_groups,
    species_name,
  ],
  app / logic / translate_multiple_choices[translate_multiple_choices],
  app / view / ces / ces_species_info[reliability_help, reliability_label, unrecorded_note],
)

# Groups in the map's layers control that show the selected species, and their raster layers
species_map_groups <- c(
  "Focal species" = "constrained",
  "Suitable places without nearby records" = "suitable_unrecorded"
)

#' @export
ces_biodiversity_ui <- function(id, i18n) {
  ns <- NS(id)

  tagList(
    card(
      title = "biodiversity_controls",
      full_screen = FALSE,
      max_height = "550px",
      card_title(i18n$t("Biodiversity")),
      card_body(
        radioButtons(
          ns("radio_group_select"),
          i18n$t("Please select a species group from the list below:"),
          species_groups,
          inline = TRUE,
          selected = "mammals"
        )
      )
    ),
    fluidRow(
      column(
        12,
        card(
          title = "biodiversity_map",
          full_screen = TRUE,
          max_height = "650px",
          card_title(i18n$t("Biodiversity mapping")),
          card_body(
            leafletOutput(ns("sp_map"), height = 600, width = "100%"),
            HTML(
              "<p>",
              "<span style='background-color: #FFFFCC; color: #000;'>",
              i18n$t("Low biodiversity")[[3]][[1]],
              "</span>
              <span style='background-color: #A1DAB4;color: #A1DAB4;'>----</span>
              <span style='background-color: #41B6C4;color: #41B6C4;'>----</span>
              <span style='background-color: #2C7FB8;color: #2C7FB8;'>----</span>
              <span style='background-color: #253494; color: #FFF;'>",
              i18n$t("High biodiversity")[[3]][[1]],
              "</span>",
              "</p>"
            ),
            textOutput(ns("selected_species")),
            unrecorded_note(i18n)
          )
        )
      ),
      column(
        12,
        card(
          id = "sp_tbl_cardwrap",
          full_screen = TRUE,
          min_height = "800px",
          card_title(i18n$t("Species list")),
          card_body(
            min_height = "1200px",
            p(i18n$t("Click on a species in the species list to show its distribution on the map")),
            p(i18n$t(reliability_help), class = "text-muted small"),
            DTOutput(ns("sp_tbl"), height = 1200)
          )
        )
      )
    )
  )
}

#' @export
ces_biodiversity_server <- function(id, ces_selected, i18n) {
  moduleServer(id, function(input, output, session) {
    msg <-
      waiter_text(message = tags$h3(i18n$t("Loading..."), style = "color: #414f2f;"))

    w <- Waiter$new(
      html = msg,
      color = "rgba(256,256,256,0.9)"
    )
    ns <- session$ns

    # Define the path to the data directory
    ces_path <- file.path(config$get("data_path"), "ces")

    # translates radio buttons - species_groups + all
    observe({
      translate_multiple_choices(
        session,
        "radio",
        input_id = "radio_group_select",
        label = "Please select a species group from the list below:",
        inline = TRUE,
        i18n,
        choices_type = "namedlist",
        selected_choice = input$radio_group_select,
        species_groups
      )
    })

    # Species list and index of SDM (Species Distribution Model) files, loaded with the tab
    cairngorms_sp_list <- reactiveVal(NULL)
    sdm_index <- reactiveVal(NULL)

    # Load the species list when CES tab is opened
    observeEvent(ces_selected(), {
      if (ces_selected() == "Biodiversity" && is.null(cairngorms_sp_list())) {
        if (file.exists(paste0(ces_path, "/cairngorms_sp_list.csv"))) {
          w$show()
          sdm_index(load_sdm_index(ces_path))
          cairngorms_sp_list(read.csv(paste0(ces_path, "/cairngorms_sp_list.csv")))
          w$hide()
        } else {
          showNotification(
            paste0(i18n$t("File missing: "), paste0(ces_path, "/cairngorms_sp_list.csv")),
            type = "error",
            closeButton = TRUE,
            duration = NULL
          )
        }
      }
    })

    # Species of the selected group that have an SDM, the most widespread in Scotland first
    species_arranged <- reactive({
      req(input$radio_group_select, cairngorms_sp_list(), sdm_index())
      sp_list <- cairngorms_sp_list()
      sp_list[sp_list[[input$radio_group_select]] %in% TRUE, ] |>
        inner_join(sdm_index(), by = "speciesKey") |>
        arrange(desc(mean_prob), common_name)
    })

    # Render the initial leaflet map with layers and controls
    output$sp_map <- renderLeaflet({
      leaflet() |>
        addTiles() |>
        addProviderTiles(
          providers$Esri.WorldImagery,
          providerTileOptions(zIndex = 1000),
          group = "ESRI World Imagery"
        ) |>
        addProviderTiles(providers$OpenTopoMap, providerTileOptions(zIndex = 1000), group = "Open Topo Map") |>
        # The whole of Scotland, including Orkney and Shetland
        setView(lng = -4.2, lat = 57.9, zoom = 6) |>
        addTiles(
          urlTemplate = "https://api.gbif.org/v2/map/occurrence/density/{z}/{x}/{y}@1x.png?style=orange.marker&bin=hex",
          attribution = "GBIF",
          group = "Biodiversity data"
        ) |>
        addLayersControl(
          baseGroups = c("Open Street Map", "ESRI World Imagery", "Open Topo Map"),
          overlayGroups = c(
            "Biodiversity hotspots", "Biodiversity data", names(species_map_groups)
          ),
          options = layersControlOptions(collapsed = FALSE)
        ) |>
        hideGroup("Biodiversity data") |>
        hideGroup(names(species_map_groups))
    })

    # Show the hotspots of the selected species group, also when the tab is opened
    observeEvent(
      {
        input$radio_group_select
        cairngorms_sp_list()
      },
      {
        req(input$radio_group_select, cairngorms_sp_list())
        w$show()
        on.exit(w$hide())

        map <- leafletProxy(ns("sp_map")) |>
          clearGroup("Biodiversity hotspots") |>
          clearGroup(names(species_map_groups)) |>
          showGroup("Biodiversity hotspots")
        output$selected_species <- renderText("")
        hotspots <- load_hotspots(ces_path, input$radio_group_select)
        if (is.null(hotspots)) {
          showNotification(
            paste0(i18n$t("File missing: "), file.path(ces_path, "sdms_summary", "hotspots.tif")),
            type = "error"
          )
        } else {
          map |>
            addRasterImage(
              hotspots,
              group = "Biodiversity hotspots",
              project = FALSE,
              opacity = 0.6,
              colors = "YlGnBu",
              options = tileOptions(zIndex = 1000)
            )
        }
      }
    )

    # Render the species table with additional columns for likelihood and priority
    output$sp_tbl <- renderDT(
      {
        species_arranged() |>
          mutate(
            image_url = paste0("<img src='", image_url, "' height='60'></img>"),
            sci_name = paste0(
              "<a target='_blank' href='https://www.gbif.org/species/",
              speciesKey,
              "'><i>",
              sci_name,
              "</i></a>"
            ),
            reliability = vapply(auc, reliability_label, "", i18n = i18n),
            records = ifelse(
              is.na(gbif_doi),
              "–",
              paste0("<a target='_blank' href='https://doi.org/", gbif_doi, "'>GBIF</a>")
            )
          ) |>
          select(
            "Vernacular name" = common_name,
            "Scientific name" = sci_name,
            " " = image_url,
            reliability,
            records
          ) |>
          rename_with(
            ~ c(i18n$t("Model reliability"), i18n$t("Source records")),
            c(reliability, records)
          )
      },
      escape = FALSE,
      selection = "single",
      class = "compact",
      options = list(
        language = list(
          search = "🔍",
          zeroRecords = "∅",
          loadingRecords = "⌛",
          info = "[_START_; _END_] ⊂ max(_TOTAL_)",
          lengthMenu = "_MENU_",
          paginate = list("previous" = "⬅️", "next" = "➡️")
        )
      )
    )

    # Species map shown last, one of species_map_groups. The two maps use the same colours, so
    # ticking one in the layers control replaces the other.
    species_map <- reactiveVal("Focal species")
    ticked_before <- reactiveVal(character(0))
    observeEvent(input$sp_map_groups, {
      ticked <- intersect(names(species_map_groups), input$sp_map_groups)
      added <- setdiff(ticked, c(ticked_before(), species_map()))
      ticked_before(ticked)
      if (length(added)) species_map(added[[1]])
    })

    # Show the map of the species selected in the table, and again when the map type changes
    observeEvent(list(input$sp_tbl_rows_selected, species_map()), ignoreInit = TRUE, {
      req(input$sp_tbl_rows_selected)
      selected_species <- species_arranged()[input$sp_tbl_rows_selected, ]
      w$show()
      on.exit(w$hide())
      rast_to_add <- read_species_raster(
        selected_species$file,
        aggregate_by = 2L,
        layer = species_map_groups[[species_map()]]
      )
      rast_to_add <- ifel(rast_to_add < 0.1, NA, rast_to_add)

      leafletProxy(ns("sp_map")) |>
        hideGroup(c("Biodiversity hotspots", setdiff(names(species_map_groups), species_map()))) |>
        clearGroup(names(species_map_groups)) |>
        showGroup(species_map()) |>
        addRasterImage(
          rast_to_add,
          group = species_map(),
          colors = "YlGnBu",
          options = tileOptions(zIndex = 1000),
          opacity = 0.6
        )

      output$selected_species <- renderText({
        paste0(
          i18n$t("Species selected: "), species_name(selected_species), ". ",
          i18n$t("Model reliability"), ": ", reliability_label(selected_species$auc, i18n)
        )
      })
    })
  })
}
