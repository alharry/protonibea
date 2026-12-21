# Readings table and project export.

mod_data_ui <- function(id) {
  ns <- shiny::NS(id)
  htmltools::tagList(
    bslib::card(
      bslib::card_header("Export"),
      bslib::card_body(
        htmltools::p(
          "Writes readings.csv, increments.csv, transects.csv, transect_points.csv and ",
          "(optionally) profiles.csv to the project's exports/ folder, plus an annotated ",
          "image for every reading in exports/annotated/."
        ),
        htmltools::div(
          class = "d-flex flex-wrap gap-3 align-items-center",
          shiny::checkboxInput(ns("ex_images"), "Annotated images", TRUE),
          shiny::checkboxInput(ns("ex_profiles"), "Intensity profiles", TRUE),
          shiny::actionButton(ns("export"), "Export to project", icon = shiny::icon("file-export"),
                              class = "btn-primary"),
          shiny::downloadButton(ns("dl_readings"), "Download readings CSV", class = "btn-sm"),
          shiny::downloadButton(ns("dl_increments"), "Download increments CSV", class = "btn-sm")
        ),
        htmltools::div(class = "pn-status mt-2", shiny::uiOutput(ns("export_result")))
      )
    ),
    bslib::card(
      bslib::card_header("All readings"),
      DT::DTOutput(ns("readings"))
    ),
    bslib::card(
      bslib::card_header(
        class = "d-flex justify-content-between align-items-center",
        "Images to retake",
        shiny::downloadButton(ns("dl_retakes"), "Download retake list CSV", class = "btn-sm")
      ),
      bslib::card_body(
        htmltools::p(class = "small text-muted mb-0",
                     "Poor photos flagged on the Measure or Annotate tab. Kept apart from the ",
                     "data (in image_flags.csv) and not included in the export."),
        DT::DTOutput(ns("retakes"))
      )
    )
  )
}

mod_data_server <- function(id, ctx) {
  shiny::moduleServer(id, function(input, output, session) {
    readings <- shiny::reactive({
      ctx$readings_rev
      p <- ctx$project
      if (is.null(p)) list() else load_readings(p$readings)
    })

    with_metadata <- function(d) {
      md <- ctx$metadata
      if (is.null(md) || !nrow(d)) return(d)
      keep <- c("fish_id", setdiff(names(md), names(d)))
      merge(d, md[, keep, drop = FALSE], by = "fish_id", all.x = TRUE, sort = FALSE)
    }

    output$readings <- DT::renderDT({
      d <- readings_table(readings())
      d <- d[, c("fish_id", "image", "otolith", "preparation", "reader", "read_number", "age",
                 "n_transects", "radius_mm", "marginal_increment_mm", "mir", "edge_type",
                 "readability", "comments", "modified")]
      DT::datatable(d, rownames = FALSE, filter = "top",
                    options = list(pageLength = 25, scrollX = TRUE)) |>
        DT::formatRound(c("radius_mm", "marginal_increment_mm", "mir"), 3)
    })

    output$dl_readings <- shiny::downloadHandler(
      filename = function() "readings.csv",
      content = function(file) {
        utils::write.csv(with_metadata(readings_table(readings())), file, row.names = FALSE,
                         na = "")
      }
    )
    output$dl_increments <- shiny::downloadHandler(
      filename = function() "increments.csv",
      content = function(file) {
        utils::write.csv(with_metadata(increments_table(readings())), file, row.names = FALSE,
                         na = "")
      }
    )

    retakes <- shiny::reactive({
      ctx$flags
      p <- ctx$project
      if (is.null(p)) retake_list(list(flags = "", links = "")) else retake_list(p)
    })
    output$retakes <- DT::renderDT({
      DT::datatable(retakes(), rownames = FALSE,
                    options = list(pageLength = 10, scrollX = TRUE, dom = "tip",
                                   language = list(emptyTable = "No images flagged.")))
    })
    output$dl_retakes <- shiny::downloadHandler(
      filename = function() {
        p <- ctx$project
        paste0(if (!is.null(p)) paste0(sanitize_name(p$name), "_"), "retake_list.csv")
      },
      content = function(file) {
        utils::write.csv(retakes(), file, row.names = FALSE, na = "")
      }
    )

    result <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$export, {
      p <- ctx$project
      if (is.null(p)) return(shiny::showNotification("Open a project first.", type = "warning"))
      files <- shiny::withProgress(message = "Exporting\u2026", {
        tryCatch(export_project(p, annotated_images = input$ex_images,
                                profiles = input$ex_profiles),
                 error = function(e) {
                   shiny::showNotification(conditionMessage(e), type = "error")
                   NULL
                 })
      })
      if (!is.null(files)) {
        result(htmltools::tagList(
          sprintf("Wrote %d files to ", length(files)), htmltools::code(p$exports)
        ))
      }
    })
    output$export_result <- shiny::renderUI(result())
  })
}
