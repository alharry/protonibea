# Annotation: image viewer, tools, profile and reading form.

mode_choices <- c(
  "Pan" = "pan",
  "Scale bar" = "scale",
  "Core" = "core",
  "Transect" = "transect",
  "Annulus" = "annulus",
  "Check" = "check"
)

edge_choices <- c(
  "Not recorded" = "",
  "Opaque" = "opaque",
  "Narrow translucent" = "narrow_translucent",
  "Wide translucent" = "wide_translucent"
)

readability_choices <- c(
  "Not recorded" = "",
  "1 \u2013 Excellent" = "1",
  "2 \u2013 Good" = "2",
  "3 \u2013 Fair" = "3",
  "4 \u2013 Poor" = "4",
  "5 \u2013 Unreadable" = "5"
)

viewer_dependency <- function() {
  www <- system.file("app", "www", package = "protonibea")
  # Add the files' modification time to the version, so browsers fetch the new
  # script and stylesheet whenever they change instead of using a cached copy.
  stamp <- max(as.integer(file.mtime(file.path(www, c("viewer.js", "viewer.css")))) %% 1e7)
  htmltools::htmlDependency(
    name = "protonibea-viewer",
    version = paste0(utils::packageVersion("protonibea"), ".", stamp),
    src = www,
    script = "viewer.js",
    stylesheet = "viewer.css"
  )
}

viewer_output <- function(id, mode_input = NULL) {
  htmltools::tagList(
    viewer_dependency(),
    htmltools::div(
      id = id, class = "pn-viewer", `data-mode` = "pan", `data-mode-input` = mode_input, tabindex = "0",
      htmltools::tags$canvas(class = "pn-image"),
      htmltools::tags$canvas(class = "pn-overlay"),
      htmltools::div(class = "pn-info", "No image loaded"),
      htmltools::div(
        class = "pn-help",
        paste("Scroll to zoom \u00b7 drag to pan \u00b7 Enter or double-click ends a transect",
              "\u00b7 right-click removes")
      )
    )
  )
}

# Display controls live in the sidebar but belong to this module.
mod_annotate_display_ui <- function(id) {
  ns <- shiny::NS(id)
  htmltools::tagList(
    shiny::sliderInput(ns("brightness"), "Brightness", min = 20, max = 300, value = 100,
                       step = 5, post = "%"),
    shiny::sliderInput(ns("contrast"), "Contrast", min = 20, max = 400, value = 100,
                       step = 5, post = "%"),
    shiny::checkboxInput(ns("invert"), "Invert", FALSE),
    shiny::checkboxInput(ns("grayscale"), "Greyscale", FALSE),
    shiny::actionButton(ns("reset_display"), "Reset", class = "btn-sm")
  )
}

mod_annotate_ui <- function(id) {
  ns <- shiny::NS(id)
  viewer_card <- bslib::card(
    full_screen = TRUE,
    bslib::card_header(
      class = "d-flex flex-wrap align-items-center gap-2",
      htmltools::div(class = "pn-mode",
                     shiny::radioButtons(ns("mode"), NULL, choices = mode_choices,
                                         selected = "pan", inline = TRUE)),
      htmltools::div(
        class = "ms-auto d-flex gap-1",
        shiny::actionButton(ns("finish_transect"), "Finish transect",
                            icon = shiny::icon("check"), class = "btn-sm",
                            title = paste("End the transect being drawn (Enter, Esc,",
                                          "or double-click the edge point)")),
        shiny::actionButton(ns("new_transect"), "New transect", icon = shiny::icon("plus"),
                            class = "btn-sm", title = "Start another transect (n)"),
        shiny::actionButton(ns("undo"), NULL, icon = shiny::icon("rotate-left"),
                            class = "btn-sm", title = "Undo (z)"),
        shiny::actionButton(ns("fit"), NULL, icon = shiny::icon("expand"),
                            class = "btn-sm", title = "Fit image (f)"),
        shiny::actionButton(ns("clear"), NULL, icon = shiny::icon("trash"),
                            class = "btn-sm btn-outline-danger",
                            title = "Clear core, transects and marks (undo with z)")
      )
    ),
    bslib::card_body(padding = 0, viewer_output(ns("viewer"), mode_input = ns("mode"))),
    bslib::card_footer(
      class = "pn-legend",
      htmltools::HTML(paste0(
        '<span><i style="background:#ff3b30"></i>core</span>',
        '<span><i style="background:#00c7ff"></i>transect (\u2605 primary)</span>',
        '<span><i style="background:#ffd60a"></i>annulus</span>',
        '<span><i style="background:#ff6ad5;border-radius:0"></i>check</span>',
        '<span><i style="background:#34c759"></i>scale bar</span>'
      ))
    )
  )

  profile_card <- bslib::card(
    bslib::card_header(
      class = "d-flex align-items-center gap-2",
      "Intensity profile",
      htmltools::span(class = "pn-status",
                      "click the profile to place a mark of the current type"),
      htmltools::div(class = "ms-auto pn-inline",
                     shiny::numericInput(ns("band"), "Band (px)", value = 5, min = 1,
                                         max = 51, step = 2, width = "110px"))
    ),
    shiny::plotOutput(ns("profile"), height = "200px", click = ns("profile_click"))
  )

  reading_card <- bslib::card(
    bslib::card_header("Reading"),
    bslib::card_body(
      shiny::uiOutput(ns("fish_info")),
      htmltools::h2(class = "mb-0", shiny::textOutput(ns("age_display"), inline = TRUE)),
      htmltools::div(class = "pn-status mb-2", shiny::textOutput(ns("age_info"))),
      shiny::checkboxInput(ns("age_override"), "Override annulus count", FALSE),
      shiny::numericInput(ns("age"), "Final age (years)", value = NA, min = 0, step = 1),
      shiny::selectInput(ns("edge_type"), "Edge type", choices = edge_choices),
      shiny::selectInput(ns("readability"), "Readability", choices = readability_choices),
      shiny::textAreaInput(ns("comments"), "Comments", rows = 2, resize = "vertical"),
      htmltools::hr(class = "my-2"),
      htmltools::h6("Calibration"),
      shiny::numericInput(ns("scale_mm"), "Scale bar length (mm)", value = 1, min = 0,
                          step = 0.1),
      htmltools::div(class = "pn-status mb-2", shiny::uiOutput(ns("calibration"))),
      htmltools::hr(class = "my-2"),
      htmltools::h6("Transects"),
      shiny::selectInput(ns("transect_sel"), NULL, choices = c("No transects" = "")),
      shiny::textInput(ns("transect_label"), NULL, placeholder = "Label, e.g. ventral"),
      htmltools::div(
        class = "d-flex gap-1 mb-2",
        shiny::actionButton(ns("make_primary"), "Make primary", class = "btn-sm",
                            title = "The primary transect's annulus count gives the age"),
        shiny::actionButton(ns("delete_transect"), "Delete", class = "btn-sm btn-outline-danger")
      ),
      htmltools::div(class = "pn-marks", shiny::tableOutput(ns("increments"))),
      htmltools::hr(class = "my-2"),
      htmltools::div(class = "pn-status mb-2", shiny::textOutput(ns("save_status"))),
      shiny::downloadButton(ns("download_image"), "Annotated image", class = "btn-sm")
    )
  )

  htmltools::tagList(
    shiny::uiOutput(ns("link_panel")),
    bslib::layout_columns(
      col_widths = c(9, 3),
      htmltools::div(viewer_card, profile_card),
      reading_card
    )
  )
}

mod_annotate_server <- function(id, ctx, nav) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    vid <- ns("viewer")
    send <- function(type, ...) {
      session$sendCustomMessage("pn-viewer", list(id = vid, type = type, ...))
    }
    notify <- function(msg, type = "warning") shiny::showNotification(msg, type = type)

    reading <- shiny::reactiveVal(NULL)
    history <- shiny::reactiveVal(list())
    active <- shiny::reactiveVal(NULL) # transect being drawn
    last_scale_mm <- shiny::reactiveVal(1)
    saved_at <- shiny::reactiveVal(NULL)

    link <- shiny::reactive({
      if (is.null(ctx$image) || is.null(ctx$links)) return(NULL)
      image_link(ctx$links, ctx$image)
    })

    fish <- shiny::reactive({
      lk <- link()
      md <- ctx$metadata
      if (is.null(lk) || is.null(md)) return(NULL)
      f <- md[md$fish_id == lk$fish_id, , drop = FALSE]
      if (nrow(f)) f[1, ] else NULL
    })

    image_path <- shiny::reactive({
      shiny::req(ctx$project, ctx$image)
      file.path(ctx$project$images, ctx$image)
    })

    # Why annotation is not possible right now, or NULL if it is.
    gate <- function() {
      if (is.null(ctx$project)) return("Open a project first.")
      if (is.null(ctx$image)) return("Choose an image first.")
      if (is.null(ctx$reader)) return("Choose your name in the Reader list first.")
      if (is.null(link())) return("Link this image to a fish before annotating.")
      NULL
    }

    reading_file <- function(r) {
      file.path(ctx$project$readings,
                reading_filename(r$image, r$reader, r$read_type, r$read_number))
    }

    persist <- function(r) {
      if (!is.null(gate())) return(r)
      existed <- file.exists(reading_file(r))
      if (!has_content(r) && !existed) return(r)
      r <- tryCatch(save_reading(r, ctx$project$readings), error = function(e) {
        notify(paste("Could not save:", conditionMessage(e)), "error")
        r
      })
      saved_at(Sys.time())
      ctx$readings_rev <- (ctx$readings_rev %||% 0) + 1
      if (!existed) ctx$status_rev <- (ctx$status_rev %||% 0) + 1
      r
    }

    commit <- function(new, undoable = TRUE) {
      old <- reading()
      if (undoable && !is.null(old)) history(c(utils::tail(history(), 99), list(old)))
      reading(persist(new))
    }

    undo <- function() {
      h <- history()
      if (!length(h)) return(notify("Nothing to undo.", "message"))
      history(h[-length(h)])
      prev <- h[[length(h)]]
      if (!is.null(active()) && !active() %in% transect_ids(prev)) active(NULL)
      reading(persist(prev))
    }

    # Image ------------------------------------------------------------------
    shiny::observeEvent(list(ctx$project, ctx$image), {
      p <- ctx$project
      img <- ctx$image
      if (is.null(p) || is.null(img)) return(send("image", src = NULL))
      path <- file.path(p$images, img)
      src <- tryCatch({
        if (needs_conversion(img)) {
          paste0(ctx$cache_prefix, "/",
                 utils::URLencode(convert_for_browser(path, ctx$cache_dir), reserved = TRUE))
        } else {
          parts <- strsplit(img, "/", fixed = TRUE)[[1]]
          paste0(ctx$img_prefix, "/",
                 paste(vapply(parts, utils::URLencode, "", reserved = TRUE), collapse = "/"))
        }
      }, error = function(e) {
        notify(conditionMessage(e), "error")
        NULL
      })
      send("image", src = src)
    }, ignoreNULL = FALSE)

    shiny::observeEvent(input$viewer_image_error, {
      notify(paste("Could not display", ctx$image), "error")
    })

    grey <- shiny::reactive({
      tryCatch(image_grey_matrix(image_path()), error = function(e) NULL)
    })

    # Reading ------------------------------------------------------------------
    shiny::observeEvent(list(ctx$project, ctx$image, ctx$reader), {
      active(NULL)
      history(list())
      saved_at(NULL)
      p <- ctx$project
      if (is.null(p) || is.null(ctx$image) || is.null(ctx$reader)) {
        reading(NULL)
        load_form(NULL)
        return()
      }
      r <- tryCatch(load_reading(p$readings, ctx$image, ctx$reader), error = function(e) {
        notify(paste("Could not read saved reading:", conditionMessage(e)), "error")
        NULL
      })
      if (is.null(r)) {
        lk <- shiny::isolate(link())
        r <- new_reading(ctx$image, ctx$reader,
                         fish_id = lk$fish_id %||% NA_character_,
                         otolith = lk$otolith %||% NA_character_,
                         preparation = lk$preparation %||% NA_character_,
                         scale_mm = last_scale_mm())
      }
      reading(r)
      load_form(r)
    }, ignoreNULL = FALSE)

    # Keep the reading's fish details in step with the image link.
    shiny::observeEvent(link(), {
      r <- reading()
      lk <- link()
      if (is.null(r) || is.null(lk)) return()
      if (identical(r$fish_id, lk$fish_id) && identical(r$otolith, lk$otolith) &&
          identical(r$preparation, lk$preparation)) return()
      r$fish_id <- lk$fish_id
      r$otolith <- lk$otolith
      r$preparation <- lk$preparation
      commit(r, undoable = FALSE)
    })

    load_form <- function(r) {
      shiny::updateCheckboxInput(session, "age_override", value = isTRUE(r$age_override))
      shiny::updateNumericInput(session, "age", value = if (is.null(r)) NA else reading_age(r))
      shiny::updateSelectInput(session, "edge_type", selected = r$edge_type %|NA|% "")
      shiny::updateSelectInput(session, "readability",
                               selected = as.character(r$readability %|NA|% ""))
      shiny::updateTextAreaInput(session, "comments", value = r$comments %||% "")
      if (!is.null(r)) {
        shiny::updateNumericInput(session, "scale_mm", value = r$scale$length_mm)
      }
    }

    # Derived form values.
    shiny::observe({
      r <- reading()
      override <- isTRUE(r$age_override)
      session$sendCustomMessage("pn-disable", list(id = ns("age"), disabled = !override))
      if (!override) {
        a <- if (is.null(r)) NA else reading_age(r)
        if (!identical(as.integer(shiny::isolate(input$age)), as.integer(a))) {
          shiny::updateNumericInput(session, "age", value = a)
        }
      }
    })

    edit_field <- function(f) {
      r <- reading()
      if (is.null(r)) return()
      new <- f(r)
      if (!identical(new, r)) commit(new, undoable = FALSE)
    }

    shiny::observeEvent(input$age_override, ignoreInit = TRUE, edit_field(function(r) {
      r$age_override <- isTRUE(input$age_override)
      if (r$age_override && is.na(r$age)) r$age <- reading_age(within_list(r, age_override = FALSE))
      r
    }))
    shiny::observeEvent(input$age, ignoreInit = TRUE, edit_field(function(r) {
      if (!isTRUE(r$age_override)) return(r)
      r$age <- suppressWarnings(as.integer(input$age))
      r
    }))
    shiny::observeEvent(input$edge_type, ignoreInit = TRUE, edit_field(function(r) {
      r$edge_type <- if (nzchar(input$edge_type)) input$edge_type else NA_character_
      r
    }))
    shiny::observeEvent(input$readability, ignoreInit = TRUE, edit_field(function(r) {
      r$readability <- if (nzchar(input$readability)) as.integer(input$readability) else NA_integer_
      r
    }))
    comments_d <- shiny::debounce(shiny::reactive(input$comments), 800)
    shiny::observeEvent(comments_d(), ignoreInit = TRUE, edit_field(function(r) {
      r$comments <- comments_d() %||% ""
      r
    }))
    shiny::observeEvent(input$scale_mm, ignoreInit = TRUE, {
      v <- suppressWarnings(as.numeric(input$scale_mm))
      if (length(v) == 1 && is.finite(v) && v > 0) last_scale_mm(v)
      edit_field(function(r) {
        if (identical(r$scale$length_mm, v)) return(r)
        set_scale_length(r, v)
      })
    })

    # Viewer interaction ------------------------------------------------------------
    shiny::observeEvent(input$viewer_click, {
      msg <- gate()
      if (!is.null(msg)) return(notify(msg))
      cl <- input$viewer_click
      r <- reading()
      x <- cl$x
      y <- cl$y
      tol <- cl$tol %||% 10
      new <- r
      if (identical(cl$action, "remove")) {
        new <- remove_nearest(r, x, y, tol)
        if (!is.null(active()) && !active() %in% transect_ids(new)) active(NULL)
      } else {
        mode <- cl$mode %||% input$mode
        if (mode == "scale") {
          new <- add_scale_point(r, x, y)
        } else if (mode == "core") {
          new <- set_core(r, x, y)
        } else if (mode == "transect") {
          if (!nrow(r$core)) return(notify("Place the core first: transects start at the core."))
          id <- active()
          if (!is.null(id) && id %in% transect_ids(r)) {
            # Clicking the last point again (or double-clicking) ends the transect.
            last <- utils::tail(r$transects[[id]]$points, 1)
            if (nrow(r$transects[[id]]$points) >= 2 &&
                sqrt((last$x - x)^2 + (last$y - y)^2) <= tol) {
              return(finish_transect())
            }
          }
          if (is.null(id) || !id %in% transect_ids(r)) {
            new <- new_transect(r)
            id <- utils::tail(transect_ids(new), 1)
            active(id)
          }
          new <- add_transect_point(new, id, x, y)
        } else if (mode %in% mark_types) {
          if (!length(usable_transects(r))) {
            return(notify("Draw a transect first; marks are placed along transects."))
          }
          new <- add_mark(r, x, y, type = mode, max_offset = tol * 4)
          if (identical(new, r)) return(notify("Click on or close to a transect."))
        }
      }
      if (!identical(new, r)) commit(new)
    })

    # Change tool from R. The viewer follows the radio buttons itself when the
    # user changes tool, so R only tells it about changes R makes; echoing
    # every change back could arrive late and undo a newer choice.
    set_mode <- function(m) {
      shiny::updateRadioButtons(session, "mode", selected = m)
      send("mode", mode = m)
    }

    start_new_transect <- function() {
      active(NULL)
      set_mode("transect")
    }

    # Stop extending the transect being drawn; the next transect click starts
    # a new one. Switches to the annulus tool, the usual next step.
    finish_transect <- function() {
      id <- active()
      if (is.null(id)) return(invisible())
      active(NULL)
      r <- reading()
      n <- if (!is.null(r) && id %in% transect_ids(r)) nrow(r$transects[[id]]$points) else 0
      if (n >= 2) {
        set_mode("annulus")
        notify(paste("Finished transect", id, "\u2013 now mark the annuli."), "message")
      }
    }

    shiny::observeEvent(input$viewer_key, {
      k <- input$viewer_key$key
      mod <- isTRUE(input$viewer_key$mod)
      if (tolower(k) == "z") return(undo())
      if (mod) return()
      switch(k,
        n = start_new_transect(),
        Enter = , Escape = finish_transect(),
        ArrowLeft = , "[" = nav$go(-1),
        ArrowRight = , "]" = nav$go(1),
        NULL
      )
    })

    shiny::observeEvent(input$new_transect, start_new_transect())
    shiny::observeEvent(input$finish_transect, finish_transect())
    shiny::observeEvent(input$undo, undo())
    shiny::observeEvent(input$fit, send("fit"))
    shiny::observeEvent(input$clear, {
      r <- reading()
      if (is.null(r)) return()
      active(NULL)
      commit(clear_marks(r))
      notify("Cleared. Press z or the undo button to restore.", "message")
    })

    shiny::observe({
      send("marks", marks = marks_payload(reading(), active()))
    })

    shiny::observe({
      send("filter", filter = list(
        brightness = input$brightness %||% 100, contrast = input$contrast %||% 100,
        invert = isTRUE(input$invert), grayscale = isTRUE(input$grayscale)
      ))
    })
    shiny::observeEvent(input$reset_display, {
      shiny::updateSliderInput(session, "brightness", value = 100)
      shiny::updateSliderInput(session, "contrast", value = 100)
      shiny::updateCheckboxInput(session, "invert", value = FALSE)
      shiny::updateCheckboxInput(session, "grayscale", value = FALSE)
    })

    # Transects -------------------------------------------------------------------
    shiny::observe({
      r <- reading()
      ids <- if (is.null(r)) character() else transect_ids(r)
      cur <- shiny::isolate(input$transect_sel)
      sel <- active() %||% (if (!is.null(cur) && cur %in% ids) cur else r$primary_transect)
      if (!length(ids)) {
        shiny::updateSelectInput(session, "transect_sel", choices = c("No transects" = ""))
        return()
      }
      labs <- vapply(ids, function(i) {
        t <- r$transects[[i]]
        paste0(i, if (nzchar(t$label %||% "")) paste0(" \u2013 ", t$label) else "",
               if (identical(i, r$primary_transect)) " (primary)" else "")
      }, "")
      shiny::updateSelectInput(session, "transect_sel", choices = stats::setNames(ids, labs),
                               selected = sel)
    })

    shiny::observeEvent(input$transect_sel, {
      r <- reading()
      id <- input$transect_sel
      lab <- if (!is.null(r) && id %in% transect_ids(r)) r$transects[[id]]$label else ""
      if (!identical(lab, shiny::isolate(input$transect_label))) {
        shiny::updateTextInput(session, "transect_label", value = lab)
      }
    })

    label_d <- shiny::debounce(shiny::reactive(input$transect_label), 800)
    shiny::observeEvent(label_d(), ignoreInit = TRUE, edit_field(function(r) {
      id <- shiny::isolate(input$transect_sel)
      if (!id %in% transect_ids(r) || identical(r$transects[[id]]$label, label_d())) return(r)
      set_transect_label(r, id, label_d())
    }))

    shiny::observeEvent(input$make_primary, edit_field(function(r) {
      id <- input$transect_sel
      if (id %in% transect_ids(r)) set_primary_transect(r, id) else r
    }))

    shiny::observeEvent(input$delete_transect, {
      r <- reading()
      id <- input$transect_sel
      if (is.null(r) || !id %in% transect_ids(r)) return()
      if (identical(active(), id)) active(NULL)
      commit(remove_transect(r, id))
    })

    # Profile ---------------------------------------------------------------------
    profile_data <- shiny::reactive({
      r <- reading()
      id <- input$transect_sel
      shiny::req(r, id %in% transect_ids(r))
      t <- r$transects[[id]]
      shiny::req(nrow(t$points) >= 2)
      m <- grey()
      shiny::validate(shiny::need(!is.null(m), "Could not read the image for the profile."))
      band <- suppressWarnings(as.numeric(input$band))
      if (!length(band) || !is.finite(band)) band <- 5
      list(r = r, id = id, profile = transect_profile(m, t$points, width = band))
    })

    output$profile <- shiny::renderPlot({
      d <- profile_data()
      r <- d$r
      ppm <- px_per_mm(r)
      f <- if (is.na(ppm)) 1 else ppm
      unit <- if (is.na(ppm)) "px" else "mm"
      pr <- d$profile
      graphics::par(mar = c(3.2, 3.6, 0.6, 0.6), mgp = c(2, 0.6, 0), cex = 0.9)
      graphics::plot(pr$distance_px / f, pr$intensity, type = "l", col = "grey25",
                     xlab = paste0("Distance from core along ", d$id, " (", unit, ")"),
                     ylab = "Intensity", las = 1, xaxs = "i")
      inc <- increment_table(r)
      inc <- inc[inc$transect == d$id, , drop = FALSE]
      a <- inc[inc$type == "annulus", , drop = FALSE]
      k <- inc[inc$type == "check", , drop = FALSE]
      graphics::abline(v = k$distance_px / f, col = "#d63fb0", lty = 2, lwd = 1.5)
      graphics::abline(v = a$distance_px / f, col = "#d4a800", lwd = 2)
      if (nrow(a)) {
        graphics::mtext(a$annulus, side = 3, at = a$distance_px / f, line = -1.2,
                        col = "#8a6d00", font = 2, cex = 0.9)
      }
    }, res = 96)

    shiny::observeEvent(input$profile_click, {
      msg <- gate()
      if (!is.null(msg)) return(notify(msg))
      d <- profile_data()
      ppm <- px_per_mm(d$r)
      dist <- input$profile_click$x * (if (is.na(ppm)) 1 else ppm)
      type <- if (identical(input$mode, "check")) "check" else "annulus"
      commit(add_mark_at_distance(d$r, d$id, dist, type))
    })

    # Outputs ---------------------------------------------------------------------
    output$fish_info <- shiny::renderUI({
      lk <- link()
      if (is.null(lk)) return(NULL)
      f <- fish()
      show <- c("species", "length_mm", "length_type", "sex", "capture_date", "location")
      vals <- if (is.null(f)) list() else as.list(f[, intersect(show, names(f)), drop = FALSE])
      vals <- vals[!vapply(vals, function(v) is.na(v) || !nzchar(as.character(v)), logical(1))]
      htmltools::div(
        class = "pn-fish mb-2",
        htmltools::div(
          class = "d-flex align-items-center",
          htmltools::strong(paste("Fish", lk$fish_id)),
          shiny::actionLink(ns("change_link"), "change", class = "ms-auto small")
        ),
        htmltools::div(class = "small",
          paste(c(paste(lk$otolith, "otolith"), lk$preparation,
                  paste(names(vals), unlist(vals), sep = ": ")), collapse = " \u00b7 ")
        )
      )
    })

    output$age_display <- shiny::renderText({
      r <- reading()
      a <- if (is.null(r)) NA else reading_age(r)
      if (is.na(a)) "Age: \u2013" else paste("Age:", a)
    })

    output$age_info <- shiny::renderText({
      r <- reading()
      if (is.null(r) || !length(r$transects)) return("Mark the core and a transect to start.")
      tt <- transect_table(r)
      parts <- paste0(tt$transect, ": ", tt$n_annuli, " annuli",
                      ifelse(tt$primary, " (primary)", ""))
      paste(parts, collapse = " \u00b7 ")
    })

    output$calibration <- shiny::renderUI({
      r <- reading()
      if (is.null(r)) return(NULL)
      ppm <- px_per_mm(r)
      n <- nrow(r$scale$points)
      if (is.na(ppm)) {
        htmltools::span(class = "text-danger",
          if (n == 1) "Click the other end of the scale bar." else
            "Not calibrated: use the Scale bar tool to click both ends of the scale bar.")
      } else {
        sprintf("Calibrated: %.1f px per mm", ppm)
      }
    })

    output$increments <- shiny::renderTable({
      r <- reading()
      shiny::req(r)
      inc <- increment_table(r)
      id <- input$transect_sel
      inc <- inc[inc$transect == id, , drop = FALSE]
      shiny::req(nrow(inc))
      mm <- !is.na(px_per_mm(r))
      data.frame(
        Mark = ifelse(inc$type == "annulus", paste0("A", inc$annulus), "check"),
        Distance = if (mm) inc$distance_mm else inc$distance_px,
        Increment = if (mm) inc$increment_mm else inc$increment_px,
        check.names = FALSE
      ) |> stats::setNames(c("Mark", paste0("Dist (", if (mm) "mm" else "px", ")"),
                             paste0("Incr (", if (mm) "mm" else "px", ")")))
    }, digits = 3, na = "", striped = TRUE, spacing = "xs", width = "100%")

    output$save_status <- shiny::renderText({
      g <- gate()
      if (!is.null(g)) return(g)
      t <- saved_at()
      if (is.null(t)) {
        r <- reading()
        if (!is.null(r) && !is.na(r$modified)) return(paste("Last saved", r$modified))
        return("Changes are saved automatically.")
      }
      paste("Saved at", format(t, "%H:%M:%S"))
    })

    output$download_image <- shiny::downloadHandler(
      filename = function() {
        r <- reading()
        sub("\\.json$", ".jpg", reading_filename(r$image, r$reader, r$read_type, r$read_number))
      },
      content = function(file) {
        render_annotated(reading(), image_path(), file, fish = fish())
      }
    )

    # Linking images to fish ---------------------------------------------------------
    fish_choices <- function() {
      md <- ctx$metadata
      if (is.null(md) || !nrow(md)) return(character())
      extra <- function(col, suffix = "") {
        if (!col %in% names(md)) return("")
        v <- md[[col]]
        ifelse(is.na(v) | !nzchar(as.character(v)), "", paste0(" \u00b7 ", v, suffix))
      }
      stats::setNames(md$fish_id, paste0(md$fish_id, extra("species"), extra("length_mm", " mm"),
                                         extra("capture_date")))
    }

    link_fields <- function(lk = NULL) {
      htmltools::tagList(
        shiny::selectizeInput(ns("link_fish"), "Fish", choices = c("", fish_choices()),
                              selected = lk$fish_id %||% "", width = "100%",
                              options = list(placeholder = "Search fish ID, species\u2026")),
        shiny::radioButtons(ns("link_otolith"), "Otolith", choices = otolith_choices,
                            selected = lk$otolith %||% "left", inline = TRUE),
        shiny::radioButtons(ns("link_prep"), "Preparation", choices = preparation_choices,
                            selected = lk$preparation %||% "whole", inline = TRUE)
      )
    }

    output$link_panel <- shiny::renderUI({
      if (is.null(ctx$project) || is.null(ctx$image) || !is.null(link())) return(NULL)
      if (!length(fish_choices())) {
        return(htmltools::div(
          class = "alert alert-warning",
          htmltools::strong("No fish in metadata.csv. "),
          "Every image must be linked to a fish in the project's metadata before it can be ",
          "aged. Add fish to ", htmltools::code("metadata.csv"),
          " and press Reload metadata."
        ))
      }
      bslib::card(
        class = "border-warning",
        bslib::card_header(class = "bg-warning-subtle",
                           paste("Link", ctx$image, "to a fish before annotating")),
        bslib::card_body(
          do.call(bslib::layout_columns, c(list(col_widths = c(5, 3, 4)), as.list(link_fields()))),
          shiny::actionButton(ns("link_go"), "Link image", icon = shiny::icon("link"),
                              class = "btn-primary")
        )
      )
    })

    shiny::observeEvent(input$change_link, {
      shiny::showModal(shiny::modalDialog(
        title = paste("Change fish for", ctx$image),
        link_fields(link()),
        htmltools::p(class = "small text-muted",
                     "Every reading of this image will be updated to the new fish when next opened."),
        footer = htmltools::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(ns("link_go"), "Save", class = "btn-primary")
        )
      ))
    })

    shiny::observeEvent(input$link_go, {
      if (!nzchar(input$link_fish %||% "")) return(notify("Choose a fish from the list."))
      ok <- tryCatch({
        link_image(ctx$project, ctx$image, input$link_fish, input$link_otolith,
                   input$link_prep, linked_by = ctx$reader %||% computer_user())
        TRUE
      }, error = function(e) {
        notify(conditionMessage(e), "error")
        FALSE
      })
      if (ok) {
        shiny::removeModal()
        ctx$links <- read_links(ctx$project)
        ctx$status_rev <- (ctx$status_rev %||% 0) + 1
      }
    })

    # Save text that is still waiting on its typing delay (comments, transect
    # label). Called before the app quits.
    flush_pending <- function() shiny::isolate({
      edit_field(function(r) {
        r$comments <- input$comments %||% ""
        id <- input$transect_sel
        lab <- input$transect_label
        if (!is.null(id) && id %in% transect_ids(r) && !is.null(lab)) {
          r <- set_transect_label(r, id, lab)
        }
        r
      })
    })

    list(flush_pending = flush_pending)
  })
}

within_list <- function(x, ...) utils::modifyList(x, list(...))

# The marks sent to the viewer.
marks_payload <- function(r, active = NULL) {
  pts <- function(df) lapply(seq_len(nrow(df)), function(i) list(x = df$x[i], y = df$y[i]))
  if (is.null(r)) {
    return(list(core = NULL, transects = list(), marks = list(),
                scale = list(points = list(), label = "")))
  }
  inc <- increment_table(r)
  list(
    core = if (nrow(r$core)) list(x = r$core$x, y = r$core$y) else NULL,
    transects = unname(lapply(r$transects, function(t) {
      list(id = t$id, label = t$label %||% "", points = pts(t$points),
           active = identical(t$id, active), primary = identical(t$id, r$primary_transect))
    })),
    marks = lapply(seq_len(nrow(inc)), function(i) {
      list(x = inc$x[i], y = inc$y[i], type = inc$type[i],
           label = if (is.na(inc$annulus[i])) "" else as.character(inc$annulus[i]))
    }),
    scale = list(points = pts(r$scale$points),
                 label = if (is.na(px_per_mm(r))) "" else paste(r$scale$length_mm, "mm"))
  )
}
