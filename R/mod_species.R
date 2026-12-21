# Species tab: one page per species, with its names, preparation, notes on
# the reading axis and its default list of measurements. Built-in species
# can be viewed; edits are saved to the shared species folder.
# See DESIGN.md ("Species tab").

mod_species_ui <- function(id) {
  ns <- shiny::NS(id)
  list_card <- bslib::card(
    bslib::card_header(
      class = "d-flex align-items-center",
      "Species",
      shiny::actionButton(ns("new"), "New\u2026", icon = shiny::icon("plus"),
                          class = "btn-outline-secondary btn-sm ms-auto",
                          title = "Add a species to the shared species folder")
    ),
    bslib::card_body(shiny::uiOutput(ns("list"))),
    bslib::card_footer(class = "small", shiny::uiOutput(ns("folder_info")))
  )
  htmltools::div(
    class = "container-fluid pt-3",
    shiny::uiOutput(ns("project_note")),
    bslib::layout_columns(col_widths = c(4, 8), list_card, shiny::uiOutput(ns("detail")))
  )
}

mod_species_server <- function(id, ctx) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    notify <- function(msg, type = "warning") shiny::showNotification(msg, type = type)
    bump <- function() ctx$species_rev <- (ctx$species_rev %||% 0) + 1

    lib <- shiny::reactive({
      ctx$species_rev
      species_library()
    })
    selected <- shiny::reactiveVal(NULL)
    shiny::observe({
      d <- lib()
      cur <- shiny::isolate(selected())
      if (is.null(cur) || !cur %in% d$id) {
        sp <- ctx$species
        selected(if (!is.na(sp %||% NA) && sp %in% d$id) sp else if (nrow(d)) d$id[1])
      }
    })
    # Show the project's species when a project is opened or its species set.
    shiny::observeEvent(list(ctx$project, ctx$species), {
      sp <- ctx$species
      if (!is.na(sp %||% NA) && sp %in% shiny::isolate(lib())$id) selected(sp)
    })
    shiny::observeEvent(input$pick, selected(input$pick))
    current <- shiny::reactive({
      ctx$species_rev
      read_species(selected())
    })

    # The shared species folder -----------------------------------------------------
    # Edits need a folder; `pending` is run once one is chosen.
    pending <- NULL
    with_folder <- function(fun) {
      if (!is.null(species_folder())) return(fun())
      pending <<- fun
      show_folder_dialog(first = TRUE)
    }

    fb_dir <- shiny::reactiveVal(NULL)
    show_folder_dialog <- function(first = FALSE) {
      start <- species_folder()
      start <- if (is.null(start)) {
        p <- ctx$project
        if (!is.null(p)) dirname(p$root) else path.expand("~")
      } else dirname(start)
      fb_dir(normalizePath(start, winslash = "/", mustWork = FALSE))
      shiny::showModal(shiny::modalDialog(
        title = "Shared species folder", size = "l", easyClose = TRUE,
        htmltools::p(
          if (first) "Edits to species are saved in a shared species folder, not in the app. ",
          "Choose a folder everyone in your team can reach (e.g. on OneDrive), so you all ",
          "use the same species defaults. Species saved there replace the built-in ones ",
          "with the same name, and app updates never overwrite them."),
        shiny::uiOutput(ns("fb_body")),
        shiny::textInput(ns("fb_new"), "Make a new folder here (optional)",
                         placeholder = "e.g. protonibea-species", width = "100%"),
        footer = htmltools::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(ns("fb_use"), "Use this folder", icon = shiny::icon("check"),
                              class = "btn-primary")
        )
      ))
    }
    shiny::observeEvent(input$set_folder, {
      pending <<- NULL
      show_folder_dialog()
    })
    shiny::observeEvent(input$fb_nav, {
      d <- input$fb_nav
      if (dir.exists(d)) fb_dir(normalizePath(d, winslash = "/"))
    })
    shiny::observeEvent(input$fb_up, fb_dir(dirname(fb_dir())))
    nav_button <- function(path, ..., class = "") {
      htmltools::tags$button(
        type = "button", class = class, `data-path` = path,
        onclick = sprintf("Shiny.setInputValue('%s', this.dataset.path, {priority: 'event'})",
                          ns("fb_nav")),
        ...
      )
    }
    output$fb_body <- shiny::renderUI({
      dir <- fb_dir()
      shiny::req(dir)
      subs <- list_subdirs(dir)
      quick <- quick_locations()
      has_species <- vapply(subs$path, function(p) length(species_dirs(p)) > 0, logical(1))
      items <- lapply(seq_len(nrow(subs)), function(i) {
        nav_button(
          subs$path[i],
          class = "list-group-item list-group-item-action d-flex align-items-center gap-2 py-1",
          shiny::icon("folder", class = "text-warning"), subs$name[i],
          if (has_species[i]) htmltools::span(class = "badge text-bg-primary ms-auto", "species")
        )
      })
      htmltools::tagList(
        htmltools::div(
          class = "d-flex flex-wrap gap-1 mb-2",
          lapply(names(quick), function(nm) {
            nav_button(quick[[nm]], class = "btn btn-sm btn-outline-secondary",
                       shiny::icon(if (nm == "Home") "house" else "folder"), nm)
          })
        ),
        htmltools::div(
          class = "d-flex align-items-center gap-2 mb-2",
          shiny::actionButton(ns("fb_up"), NULL, icon = shiny::icon("arrow-up"),
                              class = "btn-sm", title = "Up one folder") |>
            disable_if(dirname(dir) == dir),
          htmltools::tags$code(class = "small text-break", dir),
          if (length(species_dirs(dir))) {
            htmltools::span(class = "badge text-bg-primary",
                            sprintf("%d species", length(species_dirs(dir))))
          }
        ),
        htmltools::div(
          class = "list-group", style = "max-height: 35vh; overflow-y: auto;",
          if (length(items)) items else
            htmltools::div(class = "list-group-item text-muted small", "No sub-folders")
        )
      )
    })
    shiny::observeEvent(input$fb_use, {
      dir <- fb_dir()
      new <- trimws(input$fb_new %||% "")
      if (nzchar(new)) {
        if (!valid_project_name(new)) return(notify("That folder name isn't allowed."))
        dir <- file.path(dir, new)
      }
      path <- tryCatch(set_species_folder(dir), error = function(e) {
        notify(conditionMessage(e), "error")
        NULL
      })
      if (is.null(path)) return()
      shiny::removeModal()
      bump()
      fun <- pending
      pending <<- NULL
      if (!is.null(fun)) fun()
    })

    output$folder_info <- shiny::renderUI({
      ctx$species_rev
      f <- species_folder()
      htmltools::tagList(
        htmltools::div(class = "text-muted", "Shared species folder:"),
        if (is.null(f)) {
          htmltools::div("None yet: built-in species only.")
        } else {
          htmltools::tags$code(class = "text-break", f)
        },
        htmltools::div(shiny::actionLink(ns("set_folder"),
                                         if (is.null(f)) "Choose a folder\u2026" else "Change\u2026"))
      )
    })

    # Species list ------------------------------------------------------------------
    output$list <- shiny::renderUI({
      d <- lib()
      if (!nrow(d)) return(htmltools::p(class = "text-muted", "No species yet."))
      sel <- selected() %||% ""
      sp <- ctx$species %||% NA
      htmltools::div(
        class = "list-group",
        lapply(seq_len(nrow(d)), function(i) {
          htmltools::tags$button(
            type = "button",
            class = paste("list-group-item list-group-item-action",
                          if (d$id[i] == sel) "active"),
            onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})",
                              ns("pick"), d$id[i]),
            htmltools::div(
              class = "d-flex align-items-center gap-2",
              htmltools::strong(d$common_name[i]),
              if (!is.na(sp) && d$id[i] == sp) {
                htmltools::span(class = "badge text-bg-success", "this project")
              },
              htmltools::span(class = "badge text-bg-light border ms-auto",
                              if (d$edited[i]) "edited" else d$source[i])
            ),
            htmltools::div(class = "small", htmltools::em(d$scientific_name[i]))
          )
        })
      )
    })

    output$project_note <- shiny::renderUI({
      if (is.null(ctx$project)) return(NULL)
      if (!is.na(ctx$species %||% NA)) return(NULL)
      htmltools::div(
        class = "alert alert-info py-2",
        "This project's species isn't set. Pick it from the list and press ",
        htmltools::strong("Use for this project"),
        ". A project with no list of measurements yet starts with that species' defaults."
      )
    })

    # Detail ------------------------------------------------------------------------
    kind_names <- c(radius = "Radius", line = "Straight line", path = "Curved line",
                    value = "Typed value")
    output$detail <- shiny::renderUI({
      s <- current()
      if (is.null(s)) return(bslib::card(bslib::card_body("Choose a species.")))
      is_project_species <- !is.null(ctx$project) && identical(ctx$species, s$id)
      d <- lib()
      edited <- isTRUE(d$edited[d$id == s$id])
      ty <- s$measurement_types
      rows <- if (is.null(ty) || !nrow(ty)) {
        htmltools::tags$tr(htmltools::tags$td(colspan = 4, class = "text-muted",
                                              "No measurements yet."))
      } else lapply(seq_len(nrow(ty)), function(i) {
        htmltools::tags$tr(
          htmltools::tags$td(htmltools::strong(ty$label[i]),
            if (ty$reference[i]) htmltools::span(class = "badge text-bg-info ms-1", "reference"),
            if (ty$required[i] && !ty$reference[i]) {
              htmltools::span(class = "badge text-bg-secondary ms-1", "required")
            }),
          htmltools::tags$td(kind_names[[ty$kind[i]]]),
          htmltools::tags$td(ty$unit[i]),
          htmltools::tags$td(class = "small", ty$description[i])
        )
      })
      note_block <- function(title, text, empty) {
        htmltools::tagList(
          htmltools::h6(class = "mt-3", title),
          if (nzchar(text)) htmltools::p(style = "white-space: pre-wrap;", text)
          else htmltools::p(class = "text-muted small", empty)
        )
      }
      bslib::card(
        bslib::card_header(
          class = "d-flex align-items-center flex-wrap gap-2",
          htmltools::div(
            htmltools::h4(class = "mb-0", s$common_name),
            htmltools::div(htmltools::em(s$scientific_name),
              if (length(s$other_names)) {
                htmltools::span(class = "text-muted small",
                                paste0(" \u00b7 also ", paste(s$other_names, collapse = ", ")))
              })
          ),
          htmltools::div(
            class = "ms-auto d-flex gap-2",
            if (!is.null(ctx$project)) {
              if (is_project_species) {
                htmltools::span(class = "badge text-bg-success align-self-center",
                                "This project's species")
              } else {
                shiny::actionButton(ns("use"), "Use for this project", icon = shiny::icon("check"),
                                    class = "btn-sm btn-success")
              }
            },
            shiny::actionButton(ns("edit_details"), "Edit\u2026", icon = shiny::icon("pen"),
                                class = "btn-sm btn-outline-secondary")
          )
        ),
        bslib::card_body(
          htmltools::div(
            class = "small text-muted",
            "Preparation: ", names(species_preparations)[species_preparations == s$preparation],
            " \u00b7 ",
            if (s$source == "built-in") "built-in (edits are saved to the shared species folder)"
            else if (edited) {
              htmltools::tagList("edited copy of a built-in species \u00b7 ",
                                 shiny::actionLink(ns("revert"), "go back to the built-in version"))
            } else "saved in the shared species folder"
          ),
          note_block("Reading axis", s$axis_notes, "No notes yet."),
          htmltools::div(
            class = "d-flex align-items-center mt-3",
            htmltools::h6(class = "mb-0", "Default measurements"),
            shiny::actionButton(ns("edit_types"), "Edit measurements\u2026",
                                icon = shiny::icon("list-check"),
                                class = "btn-sm btn-outline-secondary ms-auto")
          ),
          htmltools::p(class = "small text-muted mt-1 mb-2",
            "New projects of this species start with this list. A project keeps its own ",
            "copy: the open project follows changes here if it was using this list ",
            "unchanged; other projects can be reset to it on the Measure tab."),
          htmltools::tags$table(
            class = "table table-sm align-middle",
            htmltools::tags$thead(htmltools::tags$tr(
              htmltools::tags$th("Measurement"), htmltools::tags$th("Kind"),
              htmltools::tags$th("Unit"), htmltools::tags$th("Where to measure it"))),
            htmltools::tags$tbody(rows)
          ),
          note_block("Notes", s$notes, "No notes yet."),
          htmltools::h6(class = "mt-3", "Example images"),
          example_images(s),
          htmltools::h6(class = "mt-3", "Ageing protocol"),
          htmltools::p(class = "text-muted small",
                       "Coming later: the ageing protocol, margin and birth-date rules.")
        )
      )
    })

    save_species <- function(s) {
      out <- tryCatch(write_species(s), error = function(e) {
        notify(conditionMessage(e), "error")
        NULL
      })
      if (is.null(out)) return(FALSE)
      bump()
      selected(out$id)
      TRUE
    }

    # Use for this project ----------------------------------------------------------
    shiny::observeEvent(input$use, {
      s <- current()
      p <- ctx$project
      if (is.null(s) || is.null(p)) return()
      set_project_species(p, s$id)
      ctx$species <- s$id
      ty <- ctx$measurement_types
      msg <- if (!is.null(ty) && !same_measurement_types(ty, s$measurement_types, wording = TRUE)) {
        paste0("This project already has its own list of measurements. To use the ",
               s$common_name, " defaults, press Reset to species defaults on the Measure tab.")
      } else ""
      notify(paste0("This project is now ", s$common_name, ". ", msg), "message")
    })

    # Edit details ------------------------------------------------------------------
    shiny::observeEvent(input$edit_details, with_folder(function() {
      s <- current()
      if (is.null(s)) return()
      shiny::showModal(shiny::modalDialog(
        title = paste("Edit", s$common_name), size = "l", easyClose = FALSE,
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::textInput(ns("ed_common"), "Common name", value = s$common_name, width = "100%"),
          shiny::textInput(ns("ed_other"), "Other names (comma separated)",
                           value = paste(s$other_names, collapse = ", "), width = "100%")
        ),
        htmltools::p(class = "small text-muted",
                     "Scientific name: ", htmltools::em(s$scientific_name),
                     " (to change it, make a new species)."),
        shiny::radioButtons(ns("ed_prep"), "Preparation", choices = species_preparations,
                            selected = s$preparation, inline = TRUE),
        shiny::textAreaInput(ns("ed_axis"), "Reading axis", value = s$axis_notes,
                             width = "100%", rows = 3,
                             placeholder = "Where the reference radius runs, and how to find it"),
        shiny::textAreaInput(ns("ed_notes"), "Notes", value = s$notes, width = "100%", rows = 3),
        footer = htmltools::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(ns("ed_save"), "Save", class = "btn-primary")
        )
      ))
    }))
    shiny::observeEvent(input$ed_save, {
      s <- current()
      if (is.null(s)) return()
      s$common_name <- trimws(input$ed_common %||% "")
      other <- trimws(strsplit(input$ed_other %||% "", ",", fixed = TRUE)[[1]])
      s$other_names <- other[nzchar(other)]
      s$preparation <- input$ed_prep %||% s$preparation
      s$axis_notes <- input$ed_axis %||% ""
      s$notes <- input$ed_notes %||% ""
      if (save_species(s)) {
        shiny::removeModal()
        notify(paste(s$common_name, "saved."), "message")
      }
    })

    # Edit measurements -------------------------------------------------------------
    chooser <- mod_types_chooser_server("chooser")
    shiny::observeEvent(input$edit_types, with_folder(function() {
      s <- current()
      if (is.null(s)) return()
      ty <- s$measurement_types %||% starter_measurement_types(
        if (s$preparation == "whole") "whole" else "sectioned")
      chooser$open(ty, title = paste(s$common_name, "default measurements"),
                   intro = "New projects of this species start with this list.",
                   on_save = function(ty) {
                     old <- s$measurement_types
                     s$measurement_types <- ty
                     ok <- save_species(s)
                     if (ok) {
                       notify(sprintf("%s: %d default measurements.", s$common_name,
                                      nrow(ty)), "message")
                       follow_defaults(s, old, ty)
                     }
                     ok
                   })
    }))

    # After the defaults change, the open project of this species follows them
    # if it was using them unchanged; if it has its own list, offer the new one.
    follow_defaults <- function(s, old, new) {
      p <- ctx$project
      proj <- ctx$measurement_types
      if (is.null(p) || !identical(ctx$species, s$id) || is.null(proj)) return()
      if (same_measurement_types(proj, new, wording = TRUE)) return()
      if (same_measurement_types(proj, old, wording = TRUE)) {
        ok <- tryCatch({ write_measurement_types(p, new); TRUE },
                       error = function(e) { notify(conditionMessage(e), "error"); FALSE })
        if (ok) {
          ctx$measurement_types <- read_measurement_types(p)
          notify(paste0("This project (", p$name, ") was using the ", s$common_name,
                        " defaults, so it now uses the new list."), "message")
        }
        return()
      }
      shiny::showNotification(
        htmltools::tagList(
          "This project (", p$name, ") has its own list of measurements, so it is ",
          "unchanged. ", shiny::actionLink(ns("apply_defaults"), "Use the new defaults here"),
          " (values already taken are kept)."
        ),
        duration = 15, type = "message", id = ns("apply_note")
      )
    }
    shiny::observeEvent(input$apply_defaults, {
      shiny::removeNotification(ns("apply_note"))
      p <- ctx$project
      s <- read_species(ctx$species)
      if (is.null(p) || is.null(s) || is.null(s$measurement_types)) return()
      ok <- tryCatch({ write_measurement_types(p, s$measurement_types); TRUE },
                     error = function(e) { notify(conditionMessage(e), "error"); FALSE })
      if (ok) {
        ctx$measurement_types <- read_measurement_types(p)
        notify(paste("This project now uses the", s$common_name, "defaults."), "message")
      }
    })

    # New species -------------------------------------------------------------------
    shiny::observeEvent(input$new, with_folder(function() {
      d <- lib()
      from <- c("Sectioned starter list" = "starter:section",
                "Whole starter list" = "starter:whole",
                stats::setNames(d$id, paste("Copy of", d$common_name)))
      shiny::showModal(shiny::modalDialog(
        title = "New species", easyClose = FALSE,
        shiny::textInput(ns("new_sci"), "Scientific name", placeholder = "e.g. Protonibea diacanthus",
                         width = "100%"),
        shiny::textInput(ns("new_common"), "Common name", placeholder = "e.g. Black jewfish",
                         width = "100%"),
        shiny::selectInput(ns("new_from"), "Start from", choices = from,
                           selected = "starter:section", width = "100%"),
        footer = htmltools::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(ns("new_save"), "Create", class = "btn-primary")
        )
      ))
    }))
    shiny::observeEvent(input$new_save, {
      from <- input$new_from %||% "starter:section"
      s <- tryCatch({
        base <- if (startsWith(from, "starter:")) NULL else read_species(from)
        new_species(input$new_sci %||% "", input$new_common %||% "", from = base,
                    preparation = sub("^starter:", "", from))
      }, error = function(e) { notify(conditionMessage(e), "error"); NULL })
      if (is.null(s)) return()
      if (s$id %in% lib()$id) {
        return(notify(paste(s$scientific_name, "is already in the list."), "error"))
      }
      if (save_species(s)) {
        shiny::removeModal()
        notify(paste(s$common_name, "added."), "message")
      }
    })

    # Go back to the built-in version -----------------------------------------------
    shiny::observeEvent(input$revert, {
      s <- current()
      if (is.null(s)) return()
      shiny::showModal(shiny::modalDialog(
        title = paste("Go back to the built-in", s$common_name, "?"),
        htmltools::p("This deletes the edited copy from the shared species folder, for ",
                     "everyone using it. Projects keep their own measurement lists."),
        footer = htmltools::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(ns("revert_ok"), "Delete the edited copy", class = "btn-danger")
        )
      ))
    })
    shiny::observeEvent(input$revert_ok, {
      s <- current()
      shiny::removeModal()
      if (is.null(s)) return()
      if (isTRUE(remove_shared_species(s$id))) {
        bump()
        notify(paste0("Back to the built-in ", s$common_name, "."), "message")
      } else {
        notify("Could not delete the edited copy.", "error")
      }
    })
  })
}

# A species' labelled example images, embedded so they need no file serving.
example_images <- function(s) {
  ex <- species_examples(s)
  if (!nrow(ex)) {
    return(htmltools::p(class = "text-muted small", "No example images yet."))
  }
  lapply(seq_len(nrow(ex)), function(i) {
    p <- ex$path[i]
    type <- switch(tolower(tools::file_ext(p)), png = "image/png", gif = "image/gif",
                   webp = "image/webp", "image/jpeg")
    src <- paste0("data:", type, ";base64,",
                  jsonlite::base64_enc(readBin(p, "raw", file.size(p))))
    htmltools::tags$figure(
      class = "figure d-block mb-3",
      htmltools::tags$img(src = src, class = "figure-img img-fluid rounded",
                          style = "max-width: 900px; width: 100%;", alt = ex$caption[i]),
      if (nzchar(ex$caption[i])) htmltools::tags$figcaption(class = "figure-caption",
                                                            ex$caption[i])
    )
  })
}
