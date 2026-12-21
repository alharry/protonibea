# Project tab: the landing page. Opening or creating a project, choosing the
# reader, and an overview of the project's progress and data problems.

mod_project_ui <- function(id, config) {
  ns <- shiny::NS(id)

  project_card <- bslib::card(
    bslib::card_header(shiny::icon("folder-open"), "Project"),
    bslib::card_body(
      shiny::uiOutput(ns("project_info")),
      htmltools::div(
        class = "d-flex flex-wrap gap-2",
        shiny::actionButton(ns("browse"), "Open project\u2026", icon = shiny::icon("folder-open"),
                            class = "btn-primary"),
        shiny::actionButton(ns("create"), "New project\u2026", icon = shiny::icon("plus")),
        shiny::actionButton(ns("reload"), "Reload", icon = shiny::icon("rotate"),
                            title = "Re-read metadata.csv, readers.csv and the images folder")
      ),
      htmltools::tags$details(
        class = "mt-2 small",
        htmltools::tags$summary(class = "text-muted", "Or type a folder path"),
        htmltools::div(
          class = "d-flex gap-2 align-items-end mt-2",
          shiny::textInput(ns("path"), NULL, value = config$project %||% "",
                           placeholder = "/path/to/project", width = "100%"),
          shiny::actionButton(ns("open"), "Open", class = "mb-3")
        )
      )
    )
  )

  reader_card <- bslib::card(
    bslib::card_header(shiny::icon("user"), "Reader"),
    bslib::card_body(
      shiny::selectInput(ns("reader"), "Who is reading?",
                         choices = c("Open a project first" = ""), width = "100%"),
      htmltools::div(
        class = "d-flex flex-wrap gap-2",
        shiny::actionButton(ns("add_reader"), "Add reader", icon = shiny::icon("user-plus")),
        shiny::actionButton(ns("start"), "Start annotating", icon = shiny::icon("pen"),
                            class = "btn-success ms-auto")
      ),
      htmltools::div(class = "mt-2", shiny::uiOutput(ns("my_progress")))
    )
  )

  htmltools::tagList(
    htmltools::div(
      class = "container-fluid pt-3",
      bslib::layout_columns(col_widths = c(7, 5), project_card, reader_card),
      shiny::uiOutput(ns("overview"))
    )
  )
}

mod_project_server <- function(id, ctx, config) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    reader_choices <- function(readers) {
      if (!nrow(readers)) return(c("Add a reader first" = ""))
      lab <- ifelse(is.na(readers$name) | !nzchar(readers$name), readers$reader_id,
                    paste0(readers$reader_id, " \u2013 ", readers$name))
      c("Choose reader" = "", stats::setNames(readers$reader_id, lab))
    }

    load_tables <- function(p) {
      ctx$metadata <- tryCatch(read_metadata(p), error = function(e) {
        shiny::showNotification(conditionMessage(e), type = "error", duration = NULL)
        NULL
      })
      ctx$readers <- read_readers(p)
      ctx$links <- read_links(p)
      ctx$flags <- read_image_flags(p)
      ctx$measurement_types <- tryCatch(read_measurement_types(p), error = function(e) {
        shiny::showNotification(paste("measurement_types.csv:", conditionMessage(e)),
                                type = "error", duration = NULL)
        NULL
      })
      ctx$measurements <- refresh_measurements(p$measurements)
      # The project's species, guessed from the metadata the first time.
      # Read from the file: the species may have been set since the project opened.
      sp <- tryCatch(jsonlite::fromJSON(file.path(p$root, "protonibea.json"))$species,
                     error = function(e) NULL) %||% NA_character_
      if (is.na(sp)) {
        sp <- tryCatch(guess_species(ctx$metadata), error = function(e) NA_character_)
        if (!is.na(sp)) {
          p <- set_project_species(p, sp)
          s <- read_species(sp)
          shiny::showNotification(paste0(
            "Species set to ", s$common_name, " (", s$scientific_name,
            ") from the metadata. Change it on the Species tab."), duration = 8)
        }
      }
      ctx$species <- sp
      p
    }

    open <- function(path) shiny::isolate({
      path <- path.expand(trimws(path))
      p <- tryCatch(open_project(path), error = function(e) {
        shiny::showNotification(conditionMessage(e), type = "error")
        NULL
      })
      if (is.null(p)) return(invisible())
      restored <- attr(p, "restored")
      if (length(restored)) {
        shiny::showNotification(
          paste0("The project's ", paste(restored, collapse = " and "),
                 if (length(restored) == 1) " folder was" else " folders were",
                 " missing, so an empty one was created.",
                 if ("images" %in% restored) " Copy your images back into images/."),
          type = "warning", duration = NULL)
      }

      key <- substr(gsub("[^a-z0-9]", "", tolower(hash_string(p$root))), 1, 10)
      ctx$img_prefix <- paste0("pn-img-", key)
      ctx$cache_dir <- file.path(tempdir(), "protonibea-cache", key)
      dir.create(ctx$cache_dir, recursive = TRUE, showWarnings = FALSE)
      ctx$cache_prefix <- paste0("pn-cache-", key)
      served <- tryCatch({
        shiny::addResourcePath(ctx$img_prefix, p$images)
        shiny::addResourcePath(ctx$cache_prefix, ctx$cache_dir)
        TRUE
      }, error = function(e) {
        shiny::showNotification(paste("Could not open the project's images folder:",
                                      conditionMessage(e)), type = "error", duration = NULL)
        FALSE
      })
      if (!served) return(invisible())
      p <- load_tables(p)
      ctx$image <- NULL
      ctx$project <- p
      shiny::updateTextInput(session, "path", value = p$root)
      write_settings(last_project = p$root)

      remembered <- read_settings()$readers[[p$root]] %||% ""
      want <- config$reader %||% remembered
      sel <- if (want %in% ctx$readers$reader_id) want else ""
      shiny::updateSelectInput(session, "reader", choices = reader_choices(ctx$readers),
                               selected = sel)
    })

    # Open the project given at start-up, or the one used last time.
    start <- config$project %||% read_settings()$last_project %||% ""
    if (is_project(start)) {
      open(start)
    }

    shiny::observeEvent(input$open, open(input$path))

    # Folder browser ------------------------------------------------------------
    # One dialog, two modes: "open" an existing project, or choose where to
    # create a "new" one.
    fb <- shiny::reactiveValues(dir = NULL, mode = "open")

    start_dir <- function() {
      typed <- path.expand(trimws(shiny::isolate(input$path) %||% ""))
      p <- shiny::isolate(ctx$project)
      d <- if (nzchar(typed) && dir.exists(typed)) {
        if (is_project(typed)) dirname(typed) else typed
      } else if (!is.null(p)) {
        dirname(p$root)
      } else {
        path.expand("~")
      }
      normalizePath(d, winslash = "/", mustWork = FALSE)
    }

    show_browser <- function(mode) {
      fb$mode <- mode
      fb$dir <- start_dir()
      shiny::showModal(shiny::modalDialog(
        title = if (mode == "open") "Open a project" else "Create a new project",
        size = "l", easyClose = TRUE,
        if (mode == "new") {
          htmltools::tagList(
            shiny::textInput(ns("new_name"), "Project name", width = "100%",
                             placeholder = "e.g. black-jewfish-2026"),
            htmltools::p(class = "small text-muted mb-2",
                         "Choose the folder to create it in:")
          )
        },
        shiny::uiOutput(ns("fb_body")),
        footer = shiny::uiOutput(ns("fb_footer"), class = "d-flex gap-2 align-items-center w-100")
      ))
    }

    shiny::observeEvent(input$browse, show_browser("open"))
    shiny::observeEvent(input$create, show_browser("new"))
    shiny::observeEvent(input$fb_nav, {
      d <- input$fb_nav
      if (dir.exists(d)) fb$dir <- normalizePath(d, winslash = "/")
    })
    shiny::observeEvent(input$fb_up, fb$dir <- dirname(fb$dir))

    nav_button <- function(path, ..., class = "") {
      htmltools::tags$button(
        type = "button", class = class, `data-path` = path,
        onclick = sprintf("Shiny.setInputValue('%s', this.dataset.path, {priority: 'event'})",
                          ns("fb_nav")),
        ...
      )
    }

    output$fb_body <- shiny::renderUI({
      dir <- fb$dir
      shiny::req(dir)
      subs <- list_subdirs(dir)
      quick <- quick_locations()
      items <- lapply(seq_len(nrow(subs)), function(i) {
        nav_button(
          subs$path[i],
          class = "list-group-item list-group-item-action d-flex align-items-center gap-2 py-1",
          shiny::icon(if (subs$is_project[i]) "fish" else "folder",
                      class = if (subs$is_project[i]) "text-primary" else "text-warning"),
          subs$name[i],
          if (subs$is_project[i]) {
            htmltools::span(class = "badge text-bg-primary ms-auto", "project")
          }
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
          if (is_project(dir)) htmltools::span(class = "badge text-bg-primary", "project")
        ),
        htmltools::div(
          class = "list-group", style = "max-height: 45vh; overflow-y: auto;",
          if (length(items)) items else
            htmltools::div(class = "list-group-item text-muted small", "No sub-folders")
        )
      )
    })

    output$fb_footer <- shiny::renderUI({
      dir <- fb$dir
      shiny::req(dir)
      cancel <- shiny::modalButton("Cancel")
      if (fb$mode == "open") {
        if (is_project(dir)) {
          htmltools::tagList(
            htmltools::span(class = "me-auto small text-muted",
                            "This folder is a protonibea project."),
            cancel,
            shiny::actionButton(ns("fb_open"), paste("Open", basename(dir)),
                                icon = shiny::icon("folder-open"), class = "btn-primary")
          )
        } else {
          htmltools::tagList(
            htmltools::span(class = "me-auto small text-muted",
              "Go into a folder marked ", htmltools::span(class = "badge text-bg-primary", "project"),
              " to open it."),
            cancel
          )
        }
      } else {
        name <- trimws(input$new_name %||% "")
        target <- file.path(dir, name)
        msg <- if (!nzchar(name)) {
          "Type a name for the project."
        } else if (!valid_project_name(name)) {
          "The name can't contain / \\ : * ? \" < > |"
        } else if (is_project(target)) {
          "A project with this name already exists here; it will be opened."
        } else {
          htmltools::tagList("Will create ", htmltools::tags$code(target))
        }
        htmltools::tagList(
          htmltools::span(class = "me-auto small text-muted text-break", msg),
          cancel,
          shiny::actionButton(ns("fb_create"), "Create project", icon = shiny::icon("plus"),
                              class = "btn-primary") |>
            disable_if(!valid_project_name(name))
        )
      }
    })

    shiny::observeEvent(input$fb_open, {
      shiny::removeModal()
      open(fb$dir)
    })

    shiny::observeEvent(input$fb_create, {
      name <- trimws(input$new_name %||% "")
      if (!valid_project_name(name)) return()
      target <- file.path(fb$dir, name)
      if (is_project(target)) {
        shiny::removeModal()
        return(open(target))
      }
      ok <- tryCatch({ create_project(target, name = name); TRUE }, error = function(e) {
        shiny::showNotification(paste("Could not create the project:", conditionMessage(e)),
                                type = "error")
        FALSE
      })
      if (ok) {
        shiny::removeModal()
        open(target)
        shiny::showNotification(
          htmltools::tagList(
            "Project created. Next: import your fish metadata (Link tab \u2192 ",
            htmltools::strong("Import metadata\u2026"), "), then copy images into ",
            htmltools::code("images/"), "."
          ),
          duration = 15)
      }
    })

    shiny::observeEvent(input$reload, {
      shiny::req(ctx$project)
      load_tables(ctx$project)
      sel <- shiny::isolate(input$reader)
      shiny::updateSelectInput(session, "reader", choices = reader_choices(ctx$readers),
                               selected = sel)
      ctx$images_rev <- (ctx$images_rev %||% 0) + 1
      shiny::showNotification("Reloaded metadata, readers and images.")
    })

    shiny::observeEvent(input$reader, {
      r <- input$reader
      ctx$reader <- if (nzchar(r)) r else NULL
      if (nzchar(r) && !is.null(ctx$project)) {
        s <- read_settings()
        readers <- s$readers %||% list()
        readers[[ctx$project$root]] <- r
        write_settings(readers = readers)
      }
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$add_reader, {
      if (is.null(ctx$project)) {
        shiny::showNotification("Open a project first.", type = "warning")
        return()
      }
      shiny::showModal(shiny::modalDialog(
        title = "Add reader",
        shiny::textInput(ns("new_reader_id"), "Reader ID (e.g. initials)"),
        shiny::textInput(ns("new_reader_name"), "Full name"),
        footer = htmltools::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(ns("add_reader_ok"), "Add", class = "btn-primary")
        )
      ))
    })

    shiny::observeEvent(input$add_reader_ok, {
      id <- trimws(input$new_reader_id)
      ok <- tryCatch({
        add_reader(ctx$project, id, trimws(input$new_reader_name))
        TRUE
      }, error = function(e) {
        shiny::showNotification(conditionMessage(e), type = "error")
        FALSE
      })
      if (ok) {
        shiny::removeModal()
        ctx$readers <- read_readers(ctx$project)
        shiny::updateSelectInput(session, "reader", choices = reader_choices(ctx$readers),
                                 selected = id)
      }
    })

    # Overview ------------------------------------------------------------------
    output$has_project <- shiny::reactive(!is.null(ctx$project))
    shiny::outputOptions(output, "has_project", suspendWhenHidden = FALSE)

    overview <- shiny::reactive({
      ctx$readings_rev
      ctx$links
      ctx$metadata
      ctx$readers
      ctx$images_rev
      p <- ctx$project
      if (is.null(p)) return(NULL)
      project_overview(p)
    })

    output$project_info <- shiny::renderUI({
      p <- ctx$project
      if (is.null(p)) return(NULL)
      htmltools::div(
        class = "mb-3",
        htmltools::h4(class = "mb-1", p$name),
        htmltools::tags$code(class = "small", p$root),
        htmltools::div(class = "small mt-1", shiny::uiOutput(ns("species_info"), inline = TRUE))
      )
    })
    output$species_info <- shiny::renderUI({
      ctx$species_rev
      s <- read_species(ctx$species)
      to_tab <- shiny::actionLink(ns("to_species"), if (is.null(s)) "Choose\u2026" else "change")
      if (is.null(s)) {
        return(htmltools::tagList(htmltools::span(class = "text-muted", "Species: not set."),
                                  to_tab))
      }
      htmltools::tagList("Species: ", htmltools::strong(s$common_name), " ",
                         htmltools::em(s$scientific_name), " \u00b7 ", to_tab)
    })
    shiny::observeEvent(input$to_species, {
      bslib::nav_select("main", "species", session = session$rootScope())
    })

    output$my_progress <- shiny::renderUI({
      ov <- overview()
      r <- ctx$reader
      if (is.null(ov)) return(NULL)
      if (is.null(r)) {
        return(htmltools::span(class = "text-warning-emphasis",
                               "Choose your name to start annotating."))
      }
      row <- ov$readers[ov$readers$reader == r, , drop = FALSE]
      n <- if (nrow(row)) row$images_read else 0L
      total <- ov$counts[["linked"]]
      pct <- if (total > 0) round(100 * n / total) else 0
      htmltools::tagList(
        htmltools::div(class = "small mb-1",
                       sprintf("You have read %d of %d linked images", n, total)),
        htmltools::div(
          class = "progress", role = "progressbar", style = "height: 0.6rem;",
          htmltools::div(class = "progress-bar bg-success", style = sprintf("width: %d%%", pct))
        )
      )
    })

    # Images with a measurement problem (calibration, left vs right, ...).
    measure_checks <- shiny::reactive({
      ty <- ctx$measurement_types
      if (is.null(ctx$project) || is.null(ty) || !length(ctx$measurements)) return(character())
      d <- measurement_plot_data(ctx$measurements, ty, ctx$links, ctx$metadata)
      unique(measurement_checks(d, ty)$image)
    })

    output$overview <- shiny::renderUI({
      ov <- overview()
      if (is.null(ov)) return(welcome_ui(ns))
      k <- ov$counts
      ck <- ov$checks
      check_item <- function(items, text, fix) {
        if (!length(items)) return(NULL)
        htmltools::tags$li(
          htmltools::strong(sprintf("%d %s", length(items), text)),
          htmltools::span(class = "small text-muted", paste0(" \u2013 ", fix))
        )
      }
      checks <- htmltools::tagList(
        check_item(ck$unlinked_images, "image(s) not linked to a fish",
                   "they can't be annotated until linked"),
        check_item(ck$links_unknown_fish, "image(s) linked to a fish not in metadata.csv",
                   "add the fish to metadata.csv or relink"),
        check_item(ck$links_missing_image, "linked image(s) missing from images/",
                   "restore the file or unlink it"),
        check_item(ck$readings_missing_image, "reading(s) whose image is missing",
                   "restore the image file to images/"),
        check_item(ck$fish_without_images, "fish with no images yet",
                   "fine if still to be imaged"),
        check_item(measure_checks(), "measurement check(s)",
                   "see Checks on the Measure tab")
      )
      link_issues <- length(ck$unlinked_images) + length(ck$links_unknown_fish) +
        length(ck$links_missing_image)
      n_checks <- sum(lengths(ck[setdiff(names(ck), "fish_without_images")])) + length(measure_checks())

      readers <- ov$readers
      reader_rows <- if (nrow(readers)) {
        lapply(seq_len(nrow(readers)), function(i) {
          htmltools::tags$tr(
            htmltools::tags$td(readers$reader[i]),
            htmltools::tags$td(readers$name[i] %|NA|% ""),
            htmltools::tags$td(class = "text-end", readers$images_read[i]),
            htmltools::tags$td(class = "text-end", readers$aged[i]),
            htmltools::tags$td(style = "width: 35%",
              htmltools::div(
                class = "progress", style = "height: 0.6rem; margin-top: 0.45rem;",
                htmltools::div(class = "progress-bar",
                               style = sprintf("width: %s%%", readers$percent_of_linked[i] %|NA|% 0))
              ))
          )
        })
      }

      htmltools::tagList(
        bslib::layout_column_wrap(
          width = "180px", fill = FALSE, class = "mb-3",
          bslib::value_box("Fish", k[["fish"]], showcase = shiny::icon("fish"),
                           htmltools::p("in metadata.csv")),
          bslib::value_box("Images", k[["images"]], showcase = shiny::icon("image"),
                           htmltools::p(sprintf("%d linked to a fish", k[["linked"]]))),
          bslib::value_box("Readings", k[["readings"]], showcase = shiny::icon("pen"),
                           htmltools::p("saved so far")),
          bslib::value_box("Readers", k[["readers"]], showcase = shiny::icon("users"),
                           htmltools::p("in readers.csv"))
        ),
        bslib::layout_columns(
          col_widths = c(6, 6),
          bslib::card(
            bslib::card_header(shiny::icon("chart-simple"), "Progress by reader"),
            if (nrow(readers)) {
              htmltools::tags$table(
                class = "table table-sm mb-0",
                htmltools::tags$thead(htmltools::tags$tr(
                  htmltools::tags$th("Reader"), htmltools::tags$th("Name"),
                  htmltools::tags$th(class = "text-end", "Images read"),
                  htmltools::tags$th(class = "text-end", "Aged"),
                  htmltools::tags$th("Of linked images")
                )),
                htmltools::tags$tbody(reader_rows)
              )
            } else {
              htmltools::p(class = "text-muted", "No readers yet. Use Add reader.")
            }
          ),
          bslib::card(
            bslib::card_header(
              shiny::icon(if (n_checks) "triangle-exclamation" else "circle-check"),
              "Data checks"
            ),
            if (any(lengths(ck) > 0)) {
              htmltools::tagList(
                htmltools::tags$ul(class = "mb-2", checks),
                if (link_issues) {
                  shiny::actionButton(ns("to_link"), "Go to the Link tab",
                                      icon = shiny::icon("link"), class = "btn-sm btn-outline-primary")
                }
              )
            } else {
              htmltools::p(class = "text-success mb-0", "No problems found.")
            }
          )
        )
      )
    })

    shiny::observeEvent(input$to_link, {
      bslib::nav_select("main", "link", session = session$rootScope())
    })

    # Buttons on the welcome page.
    shiny::observeEvent(input$try_example, {
      path <- example_project()
      open(path)
      shiny::showNotification(
        "Opened the example project. It is a temporary copy: changes are lost when R closes.",
        duration = 8)
    })

    shiny::observeEvent(input$start, {
      bslib::nav_select("main", "annotate", session = session$rootScope())
      if (is.null(ctx$reader)) {
        shiny::showNotification("Choose your name in the Reader list first.", type = "warning")
      }
    })
  })
}

welcome_ui <- function(ns) {
  step <- function(n, title, ...) {
    htmltools::div(
      class = "d-flex gap-3 mb-3",
      htmltools::div(class = "pn-step", n),
      htmltools::div(htmltools::strong(title), htmltools::div(class = "text-muted", ...))
    )
  }
  bslib::card(
    bslib::card_header(shiny::icon("fish"), "Welcome to protonibea"),
    bslib::card_body(
      htmltools::p("Annotate otolith images, assign ages, and export measurements for ",
                   "ageing, precision and back-calculation."),
      bslib::layout_columns(
        col_widths = c(7, 5),
        htmltools::div(
          step(1, "Open or create a project",
               "Click Open project\u2026 to find an existing project, or New project\u2026 to set one up."),
          step(2, "Add your fish and images, and link them",
               "Import your fish metadata on the Link tab (a CSV with a fish_id column), ",
               "copy images into the images/ folder, then link each image to its fish."),
          step(3, "Choose your name and start annotating",
               "Only linked images can be annotated.")
        ),
        htmltools::div(
          class = "text-center p-3 rounded bg-body-tertiary",
          htmltools::p(htmltools::strong("New here?")),
          htmltools::p(class = "small text-muted",
                       "Explore a temporary example project with synthetic otoliths."),
          shiny::actionButton(ns("try_example"), "Try the example project",
                              icon = shiny::icon("flask"), class = "btn-outline-primary")
        )
      )
    )
  )
}

# Short stable hash of a string (for resource path names).
hash_string <- function(x) {
  f <- tempfile()
  on.exit(unlink(f))
  writeLines(x, f)
  unname(tools::md5sum(f))
}
