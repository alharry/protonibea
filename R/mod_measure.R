# Measure tab: calibrate the image, place the core, and take the project's
# named measurements (reference radius, other lines, typed values) before
# any ageing. Readings of the image then use its scale, core and radius.

measure_mode_choices <- c("Pan" = "pan", "Scale bar" = "scale", "Core" = "core",
                          "Measure" = "measure")

mod_measure_ui <- function(id) {
  ns <- shiny::NS(id)
  sidebar <- bslib::sidebar(
    width = 320,
    bslib::accordion(
      open = "Image",
      bslib::accordion_panel("Image", icon = shiny::icon("image"),
                             mod_images_ui(ns("images"), "measure")),
      bslib::accordion_panel("Display", icon = shiny::icon("sliders"),
                             mod_annotate_display_ui(id)),
      bslib::accordion_panel(
        "Keyboard shortcuts", icon = shiny::icon("keyboard"),
        htmltools::div(
          class = "pn-kbd small",
          shortcut("p", "pan"), shortcut("s", "scale bar"), shortcut("c", "core"),
          shortcut("m", "measure the chosen measurement"),
          shortcut("Enter", "finish a curved measurement"),
          shortcut("z", "undo"), shortcut("f", "fit image"),
          shortcut("+ / \u2212", "zoom"),
          shortcut("\u2190 / \u2192", "previous / next image"),
          htmltools::p(class = "mt-2 mb-0",
                       "Right-click or shift-click removes the nearest point.")
        )
      )
    )
  )

  viewer_card <- bslib::card(
    full_screen = TRUE,
    bslib::card_header(
      class = "d-flex flex-wrap align-items-center gap-2",
      htmltools::div(class = "pn-mode",
                     shiny::radioButtons(ns("mode"), NULL, choices = measure_mode_choices,
                                         selected = "pan", inline = TRUE)),
      htmltools::div(
        class = "ms-auto d-flex gap-1",
        shiny::actionButton(ns("undo"), NULL, icon = shiny::icon("rotate-left"),
                            class = "btn-sm", title = "Undo (z)"),
        shiny::actionButton(ns("fit"), NULL, icon = shiny::icon("expand"),
                            class = "btn-sm", title = "Fit image (f)")
      )
    ),
    bslib::card_body(padding = 0,
                     viewer_output(ns("viewer"), mode_input = ns("mode"),
                                   modes = unname(measure_mode_choices),
                                   help = paste("Scroll to zoom \u00b7 drag to pan \u00b7",
                                                "right-click removes the nearest point"))),
    bslib::card_footer(
      class = "pn-legend",
      htmltools::HTML(paste0(
        '<span><i style="background:#34c759"></i>scale bar</span>',
        '<span><i style="background:#ff3b30"></i>core</span>',
        '<span><i style="background:#00c7ff"></i>reference radius</span>',
        '<span><i style="background:#ff9f0a"></i>other measurements</span>'
      ))
    )
  )

  side_card <- bslib::card(
    bslib::card_header(
      class = "d-flex align-items-center",
      "Measurements",
      shiny::actionButton(ns("edit_types"), "Choose\u2026", icon = shiny::icon("list-check"),
                          class = "btn-outline-secondary btn-sm ms-auto",
                          title = "Choose what is measured on every otolith in this project")
    ),
    bslib::card_body(
      shiny::uiOutput(ns("fish_info")),
      shiny::uiOutput(ns("ready")),
      htmltools::h6("Calibration"),
      shiny::numericInput(ns("scale_mm"), "Scale bar length (mm)", value = 1, min = 0,
                          step = 0.1),
      htmltools::div(class = "pn-status mb-2", shiny::uiOutput(ns("calibration"))),
      htmltools::h6("Measure"),
      htmltools::div(class = "small text-muted mb-1",
                     "Choose a measurement, then click on the image. \u00d7 deletes it."),
      shiny::uiOutput(ns("measure_list")),
      shiny::uiOutput(ns("values_ui")),
      shiny::checkboxGroupInput(ns("condition"), "Otolith condition",
                                choices = otolith_conditions),
      shiny::textAreaInput(ns("comments"), "Comments", rows = 2, resize = "vertical"),
      htmltools::div(class = "pn-status mb-2", shiny::textOutput(ns("save_status"))),
      htmltools::div(
        class = "d-flex gap-2 flex-wrap",
        shiny::actionButton(ns("to_annotate"), "Annotate this image",
                            icon = shiny::icon("arrow-right"), class = "btn-primary btn-sm"),
        shiny::actionButton(ns("clear_image"), "Clear image", icon = shiny::icon("eraser"),
                            class = "btn-outline-danger btn-sm",
                            title = "Delete the scale bar, core and all measurements on this image")
      )
    )
  )

  bslib::layout_sidebar(
    sidebar = sidebar, border = FALSE, fillable = FALSE,
    shiny::uiOutput(ns("setup")),
    bslib::layout_columns(col_widths = c(8, 4), viewer_card, side_card)
  )
}

mod_measure_server <- function(id, ctx) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    vid <- ns("viewer")
    send <- function(type, ...) {
      session$sendCustomMessage("pn-viewer", list(id = vid, type = type, ...))
    }
    notify <- function(msg, type = "warning") shiny::showNotification(msg, type = type)

    nav <- mod_images_server("images", ctx, "measure")

    meas <- shiny::reactiveVal(NULL)
    chosen <- shiny::reactiveVal(NULL) # measurement being taken (source of truth)
    history <- shiny::reactiveVal(list())
    last_scale_mm <- shiny::reactiveVal(1)
    saved_at <- shiny::reactiveVal(NULL)

    types <- shiny::reactive(ctx$measurement_types)
    drawn_types <- shiny::reactive({
      ty <- types()
      if (is.null(ty)) ty else ty[ty$kind != "value", , drop = FALSE]
    })

    link <- shiny::reactive({
      if (is.null(ctx$measure_image) || is.null(ctx$links)) return(NULL)
      image_link(ctx$links, ctx$measure_image)
    })

    fish <- shiny::reactive({
      lk <- link()
      md <- ctx$metadata
      if (is.null(lk) || is.null(md)) return(NULL)
      f <- md[md$fish_id == lk$fish_id, , drop = FALSE]
      if (nrow(f)) f[1, , drop = FALSE] else NULL
    })

    gate <- function() {
      if (is.null(ctx$project)) return("Open a project first.")
      if (is.null(types())) return("Choose a list of measurements first (above).")
      if (is.null(ctx$measure_image)) return("Choose an image first.")
      if (is.null(link())) return("This image isn't linked to a fish. Link it on the Link tab.")
      NULL
    }

    # Setup: a project needs a list of measurements --------------------------------
    output$setup <- shiny::renderUI({
      if (is.null(ctx$project) || !is.null(types())) return(NULL)
      htmltools::div(
        class = "alert alert-info",
        htmltools::h5("Choose what to measure"),
        htmltools::p(
          "A project is one species, and the same measurements are taken on every ",
          "otolith in it. Tick them from a list of common otolith measurements or add ",
          "your own. One radius is the ", htmltools::strong("reference radius"),
          ": the axis annulus distances are measured along. You can change the list ",
          "later with ", htmltools::strong("Choose\u2026"), "."
        ),
        shiny::actionButton(ns("setup_choose"), "Choose measurements\u2026",
                            icon = shiny::icon("list-check"), class = "btn-primary")
      )
    })
    use_types <- function(ty) {
      ok <- tryCatch({ write_measurement_types(ctx$project, ty); TRUE },
                     error = function(e) { notify(conditionMessage(e), "error"); FALSE })
      if (ok) ctx$measurement_types <- read_measurement_types(ctx$project)
      ok
    }

    # Load and save ---------------------------------------------------------------
    measurement_file <- function(img) {
      file.path(ctx$project$measurements, measurement_filename(img))
    }

    # Start an unmeasured image from the scale and core of an existing reading,
    # so images read before the Measure tab existed need only their radius.
    from_readings <- function(m) {
      rs <- tryCatch(load_readings(ctx$project$readings), error = function(e) list())
      rs <- Filter(function(r) identical(r$image, m$image) && !is.na(px_per_mm(r)), rs)
      if (!length(rs)) return(m)
      r <- rs[[1]]
      m$scale <- r$scale
      if (nrow(r$core)) m <- measure_core(m, r$core$x, r$core$y)
      m
    }

    shiny::observeEvent(list(ctx$project, ctx$measure_image), {
      history(list())
      saved_at(NULL)
      img <- ctx$measure_image
      if (is.null(ctx$project) || is.null(img)) {
        meas(NULL)
        load_form(NULL)
        return()
      }
      m <- shiny::isolate(ctx$measurements[[img]])
      if (is.null(m)) {
        lk <- shiny::isolate(link())
        m <- new_measurement(img, fish_id = lk$fish_id %||% NA_character_,
                             otolith = lk$otolith %||% NA_character_,
                             preparation = lk$preparation %||% NA_character_,
                             scale_mm = last_scale_mm())
        m <- from_readings(m)
      }
      meas(m)
      load_form(m)
      select_next(m)
      if (is.null(shiny::isolate(chosen()))) {
        ty <- shiny::isolate(drawn_types())
        if (!is.null(ty) && nrow(ty)) choose(ty$id[1])
      }
    }, ignoreNULL = FALSE)

    # Someone else changed this image's measurement (picked up on a tab switch).
    shiny::observeEvent(ctx$measurements, {
      m <- meas()
      img <- ctx$measure_image
      if (is.null(m) || is.null(img)) return()
      stored <- ctx$measurements[[img]]
      if (!is.null(stored) && !identical(stored$modified, m$modified) &&
          !identical(stored$modified, NA_character_)) {
        meas(stored)
        load_form(stored)
      }
    })

    persist <- function(m) {
      if (!is.null(gate())) return(m)
      img <- m$image
      existed <- file.exists(measurement_file(img))
      if (!has_measurement_content(m) && !existed) return(m)
      lk <- link()
      m$fish_id <- lk$fish_id
      m$otolith <- lk$otolith
      m$preparation <- lk$preparation
      m$measured_by <- ctx$reader %||% computer_user()
      saved <- tryCatch(save_measurement(m, ctx$project$measurements), error = function(e) {
        notify(paste("Could not save:", conditionMessage(e)), "error")
        NULL
      })
      if (is.null(saved)) return(m)
      ms <- ctx$measurements %||% list()
      ms[[img]] <- saved
      mt <- attr(ms, "mtimes")
      if (!is.null(mt)) {
        mt[measurement_filename(img)] <- file.mtime(measurement_file(img))
        attr(ms, "mtimes") <- mt
      }
      ctx$measurements <- ms
      n <- tryCatch(update_reading_measurements(ctx$project, saved, types()),
                    error = function(e) 0L)
      if (n > 0) ctx$readings_rev <- (ctx$readings_rev %||% 0) + 1
      saved_at(Sys.time())
      saved
    }

    commit <- function(new, undoable = TRUE) {
      old <- meas()
      if (undoable && !is.null(old)) history(c(utils::tail(history(), 99), list(old)))
      meas(persist(new))
    }

    undo <- function() {
      h <- history()
      if (!length(h)) return(notify("Nothing to undo.", "message"))
      history(h[-length(h)])
      meas(persist(h[[length(h)]]))
      load_form(meas())
    }

    edit_field <- function(f) {
      m <- meas()
      if (is.null(m)) return()
      new <- f(m)
      if (!identical(new, m)) commit(new, undoable = FALSE)
    }

    load_form <- function(m) {
      if (!is.null(m)) shiny::updateNumericInput(session, "scale_mm", value = m$scale$length_mm)
      shiny::updateCheckboxGroupInput(session, "condition",
                                      selected = if (is.null(m)) character() else m$condition)
      shiny::updateTextAreaInput(session, "comments", value = m$comments %||% "")
      ty <- shiny::isolate(types())
      if (!is.null(ty)) {
        for (id in ty$id[ty$kind == "value"]) {
          shiny::updateNumericInput(session, paste0("val_", id),
                                    value = m$values[[id]] %||% NA)
        }
      }
    }

    # Image ------------------------------------------------------------------------
    shiny::observeEvent(list(ctx$project, ctx$measure_image), {
      img <- ctx$measure_image
      if (is.null(ctx$project) || is.null(img)) return(send("image", src = NULL))
      src <- tryCatch(image_src(ctx, img), error = function(e) {
        notify(conditionMessage(e), "error")
        NULL
      })
      send("image", src = src)
    }, ignoreNULL = FALSE)

    shiny::observeEvent(input$viewer_image_error, {
      notify(paste("Could not display", ctx$measure_image), "error")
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

    shiny::observe({
      send("marks", marks = measure_payload(meas(), types(), chosen()))
    })

    # Measurement list ------------------------------------------------------------------
    # One row each for the scale bar, the core and every drawn measurement.
    # Clicking a row picks it (and its tool); x deletes it from this image.
    output$measure_list <- shiny::renderUI({
      ty <- drawn_types()
      m <- meas()
      if (is.null(ty)) return(NULL)
      act <- chosen()
      mode <- input$mode
      pick <- function(id) sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})",
                                   ns("measure_pick"), id)
      del <- function(id) {
        htmltools::tags$button(
          type = "button", class = "btn btn-link btn-sm p-0 ms-1 text-danger pn-mdel",
          title = "Delete from this image", `aria-label` = "Delete",
          onclick = paste0("event.stopPropagation();",
                           sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})",
                                   ns("measure_delete"), id)),
          "\u00d7")
      }
      row <- function(id, label, value, done, active, extra = NULL) {
        htmltools::div(
          class = paste("pn-mrow", if (active) "active", if (done) "done"),
          onclick = pick(id), role = "button",
          htmltools::span(class = "pn-mlabel", label, extra),
          htmltools::span(class = "ms-auto small text-muted", value),
          if (done) del(id)
        )
      }
      ppm <- if (is.null(m)) NA else px_per_mm(m)
      has_core <- !is.null(m) && nrow(m$core) > 0
      rows <- list(
        row("_scale", "Scale bar",
            if (is.na(ppm)) "\u2013" else sprintf("%.0f px/mm", ppm),
            !is.null(m) && nrow(m$scale$points) > 0, identical(mode, "scale")),
        row("_core", "Core", if (has_core) "\u2713" else "\u2013", has_core,
            identical(mode, "core"))
      )
      if (nrow(ty)) {
        tb <- measurement_table(m, ty)
        fmt <- ifelse(is.na(tb$value), "\u2013",
                      paste(formatC(tb$value, format = "f", digits = 3), tb$unit))
        drawn <- if (is.null(m)) character() else names(m$lines)
        rows <- c(rows, lapply(seq_len(nrow(tb)), function(i) {
          row(tb$id[i], tb$label[i], fmt[i], tb$id[i] %in% drawn,
              identical(mode, "measure") && identical(tb$id[i], act),
              list(
                if (tb$reference[i]) htmltools::span(class = "badge text-bg-info ms-1", "reference"),
                if (tb$required[i] && !tb$reference[i]) htmltools::span(class = "text-danger", " *")
              ))
        }))
      }
      htmltools::div(class = "pn-mlist mb-2", rows)
    })

    # After a measurement is finished, move on to the next one not yet taken.
    select_next <- function(m, after = NULL) {
      ty <- shiny::isolate(drawn_types())
      if (is.null(ty) || !nrow(ty)) return()
      tb <- measurement_table(m, ty)
      start <- if (is.null(after)) 0 else match(after, tb$id)
      order <- c(seq_len(nrow(tb))[seq_len(nrow(tb)) > start], seq_len(start))
      todo <- order[!tb$done[order]]
      if (length(todo)) choose(tb$id[todo[1]])
    }

    choose <- function(id) chosen(id)

    # The user picked a row: take it next.
    shiny::observeEvent(input$measure_pick, {
      id <- input$measure_pick
      if (identical(id, "_scale")) return(set_mode("scale"))
      if (identical(id, "_core")) return(set_mode("core"))
      chosen(id)
      set_mode("measure")
    })

    # Delete one thing from this image (undo brings it back).
    shiny::observeEvent(input$measure_delete, {
      m <- meas()
      if (is.null(m) || !is.null(gate())) return()
      id <- input$measure_delete
      new <- switch(id,
        "_scale" = { m$scale$points <- m$scale$points[0, , drop = FALSE]; update_calibration(m) },
        "_core" = { m$core <- m$core[0, , drop = FALSE]; m },
        remove_measurement(m, id)
      )
      if (identical(id, "_core")) {
        # Radii start at the core, so they go with it.
        ty <- drawn_types()
        for (r in intersect(names(new$lines), ty$id[ty$kind == "radius"])) {
          new <- remove_measurement(new, r)
        }
      }
      if (!identical(new, m)) {
        commit(new)
        if (!id %in% c("_scale", "_core")) chosen(id)
        notify("Deleted. Press z (or Undo) to bring it back.", "message")
      }
    })

    shiny::observeEvent(input$clear_image, {
      if (is.null(meas()) || !is.null(gate())) return()
      shiny::showModal(shiny::modalDialog(
        title = "Clear this image?",
        paste("This deletes the scale bar, core and every measurement on",
              ctx$measure_image, "(typed values too). Undo (z) brings them back",
              "until you leave the image."),
        footer = htmltools::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(ns("clear_confirm"), "Clear image", class = "btn-danger")
        )
      ))
    })
    shiny::observeEvent(input$clear_confirm, {
      shiny::removeModal()
      m <- meas()
      if (is.null(m)) return()
      commit(clear_measurement(m))
      load_form(meas())
      select_next(meas())
    })

    set_mode <- function(m) {
      shiny::updateRadioButtons(session, "mode", selected = m)
      send("mode", mode = m)
    }

    # Typed values (e.g. otolith weight) ----------------------------------------------
    output$values_ui <- shiny::renderUI({
      ty <- types()
      if (is.null(ty)) return(NULL)
      vt <- ty[ty$kind == "value", , drop = FALSE]
      m <- shiny::isolate(meas())
      lapply(seq_len(nrow(vt)), function(i) {
        lab <- paste0(vt$label[i], if (nzchar(vt$unit[i])) paste0(" (", vt$unit[i], ")"),
                      if (vt$required[i]) " *")
        htmltools::div(title = vt$description[i],
                       shiny::numericInput(ns(paste0("val_", vt$id[i])), lab,
                                           value = m$values[[vt$id[i]]] %||% NA,
                                           min = 0, step = 0.001))
      })
    })
    value_observers <- character()
    shiny::observe({
      ty <- types()
      if (is.null(ty)) return()
      for (id in setdiff(ty$id[ty$kind == "value"], value_observers)) {
        local({
          vid_ <- id
          inp <- paste0("val_", vid_)
          d <- shiny::debounce(shiny::reactive(input[[inp]]), 600)
          shiny::observeEvent(d(), ignoreInit = TRUE, ignoreNULL = FALSE, edit_field(function(m) {
            v <- suppressWarnings(as.numeric(d()))
            old <- m$values[[vid_]] %||% NA_real_
            if (identical(as.numeric(old), as.numeric(if (length(v)) v else NA))) return(m)
            set_measurement_value(m, vid_, v)
          }))
        })
        value_observers <<- c(value_observers, id)
      }
    })

    # Other fields ---------------------------------------------------------------------
    shiny::observeEvent(input$condition, ignoreInit = TRUE, ignoreNULL = FALSE,
                        edit_field(function(m) {
      new <- as.character(input$condition %||% character())
      if (setequal(new, m$condition)) return(m)
      m$condition <- new
      m
    }))
    comments_d <- shiny::debounce(shiny::reactive(input$comments), 800)
    shiny::observeEvent(comments_d(), ignoreInit = TRUE, edit_field(function(m) {
      m$comments <- comments_d() %||% ""
      m
    }))
    shiny::observeEvent(input$scale_mm, ignoreInit = TRUE, {
      v <- suppressWarnings(as.numeric(input$scale_mm))
      if (length(v) == 1 && is.finite(v) && v > 0) last_scale_mm(v)
      edit_field(function(m) {
        if (identical(m$scale$length_mm, v)) return(m)
        set_scale_length(m, v)
      })
    })

    # Viewer clicks and keys ----------------------------------------------------------
    shiny::observeEvent(input$viewer_click, {
      msg <- gate()
      if (!is.null(msg)) return(notify(msg))
      cl <- input$viewer_click
      m <- meas()
      x <- cl$x
      y <- cl$y
      tol <- cl$tol %||% 10
      if (identical(cl$action, "remove")) {
        new <- remove_nearest_measured(m, x, y, tol)
        if (!identical(new, m)) commit(new)
        return()
      }
      mode <- cl$mode %||% input$mode
      if (mode == "scale") return(commit(add_scale_point(m, x, y)))
      if (mode == "core") return(commit(measure_core(m, x, y)))
      if (mode != "measure") return()
      ty <- drawn_types()
      id <- chosen()
      if (is.null(id) || !id %in% ty$id) return(notify("Choose a measurement to take first."))
      kind <- ty$kind[ty$id == id]
      if (kind == "radius" && !nrow(m$core)) {
        return(notify("Place the core first (tool: Core): radii start at the core."))
      }
      if (kind == "path") {
        # Clicking the last point again ends a curved measurement.
        p <- m$lines[[id]]$points
        if (!is.null(p) && nrow(p) >= 2) {
          last <- utils::tail(p, 1)
          if (sqrt((last$x - x)^2 + (last$y - y)^2) <= tol) return(select_next(m, id))
        }
      }
      new <- measure_point(m, id, kind, x, y)
      commit(new)
      if (kind == "radius" || (kind == "line" && nrow(new$lines[[id]]$points) == 2)) {
        select_next(new, id)
      }
    })

    shiny::observeEvent(input$viewer_key, {
      k <- input$viewer_key$key
      if (tolower(k) == "z") return(undo())
      if (isTRUE(input$viewer_key$mod)) return()
      switch(k,
        Enter = , Escape = { m <- meas(); if (!is.null(m)) select_next(m, chosen()) },
        ArrowLeft = , "[" = nav$go(-1),
        ArrowRight = , "]" = nav$go(1),
        NULL
      )
    })
    shiny::observeEvent(input$undo, undo())
    shiny::observeEvent(input$fit, send("fit"))

    # Outputs ---------------------------------------------------------------------
    output$fish_info <- shiny::renderUI({
      lk <- link()
      if (is.null(lk)) return(NULL)
      f <- fish()
      k <- if (is.null(f)) NULL else fish_key_fields(f)
      extra <- if (is.null(f)) character() else {
        cols <- intersect(c("FL", "TL", "SL", "length_mm", "wgt", "weight", "weight_g", "sex"),
                          names(f))
        v <- vapply(cols, function(cl) as.character(f[[cl]][1]), "")
        v <- v[!is.na(v) & nzchar(v)]
        paste(names(v), v, sep = ": ")
      }
      htmltools::div(
        class = "pn-fish mb-2",
        htmltools::strong(paste("Fish", lk$fish_id)),
        htmltools::div(class = "small",
          paste(c(paste(lk$otolith, "otolith"), lk$preparation,
                  if (!is.null(k) && !is.na(k$species)) k$species, extra),
                collapse = " \u00b7 "))
      )
    })

    output$ready <- shiny::renderUI({
      m <- meas()
      ty <- types()
      if (is.null(m) || is.null(ty)) return(NULL)
      probs <- measurement_problems(m, ty)
      if (!length(probs)) {
        tb <- measurement_table(m, ty)
        miss <- tb$label[tb$required & !tb$done]
        return(htmltools::div(
          class = paste("alert py-2 small", if (length(miss)) "alert-warning" else "alert-success"),
          shiny::icon("circle-check"), " Ready to annotate.",
          if (length(miss)) paste(" Still required:", paste(miss, collapse = ", "))
        ))
      }
      htmltools::div(class = "alert alert-secondary py-2 small",
                     "Still needed before annotating: ", paste(probs, collapse = ", "), ".")
    })

    output$calibration <- shiny::renderUI({
      m <- meas()
      if (is.null(m)) return(NULL)
      ppm <- px_per_mm(m)
      n <- nrow(m$scale$points)
      if (is.na(ppm)) {
        htmltools::span(class = "text-danger",
          if (n == 1) "Click the other end of the scale bar." else
            "Not calibrated: use the Scale bar tool to click both ends of the scale bar.")
      } else {
        sprintf("Calibrated: %.1f px per mm", ppm)
      }
    })

    output$save_status <- shiny::renderText({
      g <- gate()
      if (!is.null(g)) return(g)
      t <- saved_at()
      if (!is.null(t)) return(paste("Saved at", format(t, "%H:%M:%S")))
      m <- meas()
      if (!is.null(m) && !is.na(m$modified)) {
        return(paste0("Last saved ", m$modified,
                      if (!is.na(m$measured_by)) paste(" by", m$measured_by) else ""))
      }
      "Changes are saved automatically."
    })

    shiny::observe({
      ok <- !is.null(meas()) && !is.null(types()) && measurement_ready(meas(), types())
      session$sendCustomMessage("pn-disable", list(id = ns("to_annotate"), disabled = !ok))
    })
    shiny::observeEvent(input$to_annotate, {
      ctx$image <- ctx$measure_image
      bslib::nav_select("main", "annotate", session = session$rootScope())
    })

    # Choose the project's measurements --------------------------------------------
    # A pool of candidates (the catalogue plus the project's own), ticked or not.
    pool <- shiny::reactiveVal(NULL)
    ticks <- shiny::reactiveVal(character())
    chooser_open <- shiny::reactiveVal(FALSE)
    groups <- c(section = "Sectioned otoliths", whole = "Whole otoliths",
                any = "Any preparation", own = "Your own")

    open_chooser <- function() {
      if (is.null(ctx$project)) return(notify("Open a project first."))
      cat <- measurement_catalogue()
      ty <- types()
      if (is.null(ty)) {
        # First time: tick a starter set to match most of the linked images.
        prep <- ctx$links$preparation
        whole <- sum(prep == "whole", na.rm = TRUE) > sum(prep != "whole", na.rm = TRUE)
        ty <- starter_measurement_types(if (whole) "whole" else "sectioned")
      }
      own <- ty[!ty$id %in% cat$id, , drop = FALSE]
      if (nrow(own)) {
        own$preparation <- "own"
        cat <- rbind(cat, own[, names(cat)])
      }
      pool(cat)
      ticks(ty$id)
      chooser_open(TRUE)
      shiny::showModal(shiny::modalDialog(
        title = "Measurements in this project", size = "l", easyClose = FALSE,
        htmltools::p(class = "small text-muted",
          "These are taken on every otolith in the project. Hover over a name for ",
          "how to measure it. Removing a measurement keeps values already taken; they ",
          "come back if you tick it again."),
        shiny::uiOutput(ns("chooser")),
        htmltools::hr(),
        shiny::uiOutput(ns("chooser_ref")),
        htmltools::hr(),
        htmltools::h6("Add your own"),
        bslib::layout_columns(
          col_widths = c(4, 4, 2, 2),
          shiny::textInput(ns("new_label"), "Name", placeholder = "e.g. Sulcus length"),
          shiny::selectInput(ns("new_kind"), "Kind", choices = c(
            "Radius (core to edge)" = "radius", "Straight line" = "line",
            "Curved line" = "path", "Typed value" = "value")),
          shiny::textInput(ns("new_unit"), "Unit", value = "mm"),
          htmltools::div(class = "pt-4",
            shiny::actionButton(ns("type_add"), "Add", icon = shiny::icon("plus"),
                                class = "btn-sm"))
        ),
        shiny::textInput(ns("new_description"), "How to measure it (optional)", width = "100%"),
        footer = htmltools::tagList(
          shiny::actionButton(ns("chooser_cancel"), "Cancel"),
          shiny::actionButton(ns("chooser_save"), "Save", class = "btn-primary")
        )
      ))
    }
    shiny::observeEvent(input$edit_types, open_chooser())
    shiny::observeEvent(input$setup_choose, open_chooser())
    close_chooser <- function() {
      chooser_open(FALSE)
      shiny::removeModal()
    }
    shiny::observeEvent(input$chooser_cancel, close_chooser())

    kind_names <- c(radius = "radius", line = "straight line", path = "curved line",
                    value = "typed value")
    output$chooser <- shiny::renderUI({
      d <- pool()
      shiny::req(d)
      sel <- shiny::isolate(ticks())
      boxes <- lapply(names(groups), function(g) {
        dg <- d[d$preparation == g, , drop = FALSE]
        if (!nrow(dg)) return(NULL)
        nm <- lapply(seq_len(nrow(dg)), function(i) {
          htmltools::span(
            title = dg$description[i],
            htmltools::strong(dg$label[i]),
            htmltools::span(class = "text-muted small",
              paste0(" ", kind_names[[dg$kind[i]]],
                     if (nzchar(dg$unit[i])) paste0(", ", dg$unit[i]),
                     if (nzchar(dg$description[i])) paste0(" \u00b7 ", dg$description[i])))
          )
        })
        htmltools::div(class = "mb-2",
          shiny::checkboxGroupInput(ns(paste0("pick_", g)), groups[[g]],
                                    choiceNames = nm, choiceValues = dg$id,
                                    selected = intersect(sel, dg$id), width = "100%"))
      })
      htmltools::div(boxes)
    })
    shiny::observeEvent(list(input$pick_section, input$pick_whole, input$pick_any,
                             input$pick_own), ignoreNULL = FALSE, ignoreInit = TRUE, {
      if (!chooser_open()) return()
      ticks(c(input$pick_section, input$pick_whole, input$pick_any, input$pick_own))
    })

    output$chooser_ref <- shiny::renderUI({
      d <- pool()
      shiny::req(d)
      on <- d[d$id %in% ticks(), , drop = FALSE]
      radii <- stats::setNames(on$id[on$kind == "radius"], on$label[on$kind == "radius"])
      ty <- shiny::isolate(types())
      cur <- shiny::isolate(input$pick_reference)
      if (is.null(cur) || !cur %in% radii) cur <- reference_type(ty)$id %||% character()
      if (!length(cur) || !cur %in% radii) cur <- if (length(radii)) radii[[1]] else character()
      req_cur <- shiny::isolate(input$pick_required)
      if (is.null(req_cur)) req_cur <- ty$id[ty$required] %||% character()
      bslib::layout_columns(
        col_widths = c(5, 7),
        if (length(radii)) {
          shiny::selectInput(ns("pick_reference"), "Reference radius (annuli are marked along it)",
                             choices = radii, selected = cur)
        } else {
          htmltools::div(class = "text-danger small",
                         "Tick at least one radius: one must be the reference radius.")
        },
        shiny::selectizeInput(ns("pick_required"),
          "Also required before an image counts as measured",
          choices = stats::setNames(on$id, on$label), multiple = TRUE,
          selected = intersect(req_cur, on$id),
          options = list(placeholder = "none"))
      )
    })

    shiny::observeEvent(input$chooser_save, {
      ty <- tryCatch(
        choose_measurement_types(pool(), ticks(), input$pick_reference %||% NA_character_,
                                 input$pick_required %||% character()),
        error = function(e) { notify(conditionMessage(e), "error"); NULL })
      if (is.null(ty)) return()
      if (use_types(ty)) {
        close_chooser()
        notify(sprintf("%d measurements in this project.", nrow(ty)), "message")
      }
    })

    shiny::observeEvent(input$type_add, {
      d <- pool()
      lab <- trimws(input$new_label %||% "")
      if (!nzchar(lab)) return(notify("Give the measurement a name."))
      if (tolower(lab) %in% tolower(d$label)) {
        return(notify(paste(lab, "is already in the list: tick it above.")))
      }
      id <- measurement_id(lab, d$id)
      new <- data.frame(id = id, label = lab, kind = input$new_kind,
                        unit = trimws(input$new_unit %||% ""), preparation = "own",
                        description = trimws(input$new_description %||% ""),
                        stringsAsFactors = FALSE)
      ticks(c(ticks(), id))
      pool(rbind(d, new))
      shiny::updateTextInput(session, "new_label", value = "")
      shiny::updateTextInput(session, "new_description", value = "")
    })
    shiny::observeEvent(input$new_kind, {
      shiny::updateTextInput(session, "new_unit", value = if (input$new_kind == "value") "" else "mm")
    })

    list(go = nav$go)
  })
}

# The scale bar, core and measurement lines sent to the viewer.
measure_payload <- function(m, types, active = NULL) {
  pts <- function(df) lapply(seq_len(nrow(df)), function(i) list(x = df$x[i], y = df$y[i]))
  if (is.null(m)) {
    return(list(core = NULL, transects = list(), marks = list(), lines = list(),
                scale = list(points = list(), label = "")))
  }
  ids <- names(m$lines)
  lab <- function(id) {
    if (is.null(types) || !id %in% types$id) return(id)
    types$label[types$id == id]
  }
  is_ref <- function(id) !is.null(types) && id %in% types$id[types$reference]
  shown <- if (is.null(types)) ids else intersect(ids, types$id)
  list(
    core = if (nrow(m$core)) list(x = m$core$x, y = m$core$y) else NULL,
    transects = list(),
    marks = list(),
    lines = unname(lapply(shown, function(id) {
      l <- m$lines[[id]]
      list(id = id, label = lab(id), kind = l$kind, points = pts(l$points),
           reference = is_ref(id), active = identical(id, active))
    })),
    scale = list(points = pts(m$scale$points),
                 label = if (is.na(px_per_mm(m))) "" else paste(m$scale$length_mm, "mm"))
  )
}
