# Image list and navigation (sidebar), used by the Measure and Annotate tabs.

images_text <- list(
  annotate = list(skip = "Skip images I have read", legend = "\u2713 read by you \u00b7 \u25cb not read yet",
                  done = "read by you", all_done = "You have read every image."),
  measure = list(skip = "Skip measured images",
                 legend = "\u2713 measured \u00b7 \u25cb not finished",
                 done = "measured", all_done = "Every image is measured.")
)

mod_images_ui <- function(id, kind = "annotate") {
  ns <- shiny::NS(id)
  txt <- images_text[[kind]]
  htmltools::tagList(
    shiny::uiOutput(ns("context")),
    shiny::selectizeInput(ns("image"), NULL, choices = NULL, width = "100%",
                          options = list(placeholder = "Open a project first")),
    bslib::layout_columns(
      col_widths = c(6, 6), gap = "0.5rem",
      shiny::actionButton(ns("prev"), "Previous", icon = shiny::icon("arrow-left"),
                          class = "btn-sm w-100"),
      shiny::actionButton(ns("next_"), "Next", icon = shiny::icon("arrow-right"),
                          class = "btn-sm w-100")
    ),
    shiny::uiOutput(ns("flag")),
    shiny::checkboxInput(ns("todo_only"), txt$skip, FALSE),
    htmltools::div(class = "pn-status", shiny::textOutput(ns("progress"))),
    htmltools::div(class = "pn-status small mt-1", txt$legend),
    shiny::uiOutput(ns("unlinked"))
  )
}

# kind = "annotate": images linked to a fish and measured; the choice sets
# ctx$image. kind = "measure": images linked to a fish; sets ctx$measure_image.
mod_images_server <- function(id, ctx, kind = "annotate") {
  shiny::moduleServer(id, function(input, output, session) {
    txt <- images_text[[kind]]
    target <- if (kind == "annotate") "image" else "measure_image"

    all_images <- shiny::reactive({
      ctx$images_rev
      p <- ctx$project
      if (is.null(p)) character() else project_images(p)
    })

    # Only images linked to a fish in the metadata can be measured.
    linked <- shiny::reactive({
      imgs <- all_images()
      lk <- ctx$links
      md <- ctx$metadata
      if (is.null(lk) || is.null(md)) return(character())
      ok <- lk$image[lk$fish_id %in% md$fish_id]
      imgs[imgs %in% ok]
    })

    measured <- shiny::reactive({
      imgs <- linked()
      types <- ctx$measurement_types
      ms <- ctx$measurements %||% list()
      imgs[vapply(imgs, function(i) measurement_ready(ms[[i]], types), logical(1))]
    })

    # Images offered in this list.
    images <- shiny::reactive(if (kind == "annotate") measured() else linked())

    # Images that are finished, for the tick marks and "skip" option.
    done <- shiny::reactive({
      if (kind == "annotate") return(read_by_me())
      types <- ctx$measurement_types
      ms <- ctx$measurements %||% list()
      imgs <- images()
      imgs[vapply(imgs, function(i) measurement_complete(ms[[i]], types), logical(1))]
    })

    read_by_me <- shiny::reactive({
      ctx$status_rev
      p <- ctx$project
      rdr <- ctx$reader
      if (is.null(p) || is.null(rdr)) return(character())
      files <- list.files(p$readings, pattern = "\\.json$")
      imgs <- images()
      imgs[vapply(imgs, function(i) {
        startsWith(files, paste0(sanitize_name(i), "__", sanitize_name(rdr), "__")) |> any()
      }, logical(1))]
    })

    flagged <- shiny::reactive(ctx$flags$image %||% character())

    status <- shiny::reactive({
      imgs <- images()
      paste0(ifelse(imgs %in% done(), "\u2713", "\u25cb"),
             ifelse(imgs %in% flagged(), " \u2691", ""))
    })

    # The list is searched on the server, so large projects stay quick.
    show_image <- function(selected) {
      imgs <- images()
      shiny::updateSelectizeInput(
        session, "image", choices = stats::setNames(imgs, paste(status(), imgs)),
        selected = selected, server = TRUE,
        options = list(placeholder = if (length(imgs)) "Choose image"
                       else if (kind == "annotate") "No measured images yet"
                       else "No linked images yet")
      )
    }

    # Refresh the list when images or their status change. The image chosen
    # in ctx (which another tab may have just set, e.g. "Annotate this
    # image" on Measure) wins over what the list last showed.
    shiny::observe({
      imgs <- images()
      status()
      current <- shiny::isolate(ctx[[target]]) %||% shiny::isolate(input$image)
      show_image(if (!is.null(current) && current %in% imgs) current
                 else if (length(imgs)) imgs[1] else character())
    })

    # Refreshing the list (e.g. a status tick changes) briefly empties the
    # input; keep the current image then, or its undo history would be lost.
    shiny::observeEvent(input$image, {
      v <- input$image %||% ""
      if (!nzchar(v)) {
        cur <- ctx[[target]]
        if (!is.null(cur) && cur %in% images()) return()
        ctx[[target]] <- NULL
        return()
      }
      ctx[[target]] <- v
    }, ignoreNULL = FALSE)

    # Another tab chose an image (e.g. "Annotate this image" on Measure).
    shiny::observeEvent(ctx[[target]], {
      v <- ctx[[target]]
      if (!identical(v, input$image) && v %in% images()) show_image(v)
    })

    go <- function(delta) {
      imgs <- images()
      if (!length(imgs)) return(invisible())
      i <- match(input$image, imgs)
      if (is.na(i)) i <- 0
      skip <- isTRUE(input$todo_only)
      finished <- done()
      for (k in seq_along(imgs)) {
        j <- ((i - 1 + delta * k) %% length(imgs)) + 1
        if (!skip || !imgs[j] %in% finished) {
          show_image(imgs[j])
          return(invisible())
        }
      }
      shiny::showNotification(txt$all_done)
    }

    shiny::observeEvent(input$prev, go(-1))
    shiny::observeEvent(input$next_, go(1))

    output$progress <- shiny::renderText({
      imgs <- images()
      if (!length(imgs)) return("")
      i <- match(input$image, imgs)
      n_flag <- sum(imgs %in% flagged())
      paste0(sprintf("Image %s of %d \u00b7 %d %s",
                     if (is.na(i)) "-" else i, length(imgs), length(done()), txt$done),
             if (n_flag) sprintf(" \u00b7 %d flagged for retake", n_flag) else "")
    })

    # Flag a poor photo for retaking ---------------------------------------------
    # About the image, not the otolith: kept in image_flags.csv, out of the data.
    current_flag <- shiny::reactive({
      img <- input$image
      fl <- ctx$flags
      if (is.null(img) || !nzchar(img) || is.null(fl)) return(NULL)
      row <- fl[fl$image == img, , drop = FALSE]
      if (nrow(row)) row[1, ] else NULL
    })

    output$flag <- shiny::renderUI({
      img <- input$image
      if (is.null(ctx$project) || is.null(img) || !nzchar(img)) return(NULL)
      f <- current_flag()
      if (is.null(f)) {
        return(htmltools::div(
          class = "mt-2",
          shiny::actionLink(session$ns("flag_open"), "Flag image for retake",
                            icon = shiny::icon("flag"), class = "small")
        ))
      }
      who <- if (!is.na(f$flagged_by)) paste0(" (", f$flagged_by, ")") else ""
      htmltools::div(
        class = "alert alert-danger py-2 small mt-2 mb-2",
        htmltools::div(shiny::icon("flag"), htmltools::strong(" Flagged for retake: "),
                       f$reason, who),
        if (nzchar(f$note)) htmltools::div(class = "fst-italic", f$note),
        htmltools::div(
          shiny::actionLink(session$ns("flag_open"), "Change"), " \u00b7 ",
          shiny::actionLink(session$ns("flag_remove"), "Remove flag")
        )
      )
    })

    shiny::observeEvent(input$flag_open, {
      f <- current_flag()
      ns <- session$ns
      shiny::showModal(shiny::modalDialog(
        title = "Flag image for retake",
        htmltools::p(htmltools::code(input$image)),
        htmltools::p(class = "small text-muted",
                     "For a poor photo that should be taken again. This is about the image, ",
                     "not the otolith (use readability for that), and isn't added to the data. ",
                     "Flagged images are listed in the retake list on the Data tab."),
        shiny::selectInput(ns("flag_reason"), "Reason", flag_reasons,
                           selected = if (!is.null(f)) f$reason),
        shiny::textAreaInput(ns("flag_note"), "Note (optional)", value = f$note %||% "",
                             width = "100%", rows = 2,
                             placeholder = "e.g. retake at higher magnification"),
        footer = htmltools::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(ns("flag_save"), "Flag image", class = "btn-danger")
        ),
        easyClose = TRUE
      ))
    })

    shiny::observeEvent(input$flag_save, {
      p <- ctx$project
      img <- input$image
      if (is.null(p) || is.null(img) || !nzchar(img)) return(shiny::removeModal())
      ctx$flags <- tryCatch(
        flag_image(p, img, input$flag_reason, input$flag_note, ctx$reader %||% NA_character_),
        error = function(e) {
          shiny::showNotification(conditionMessage(e), type = "error")
          ctx$flags
        })
      shiny::removeModal()
    })

    shiny::observeEvent(input$flag_remove, {
      p <- ctx$project
      img <- input$image
      if (is.null(p) || is.null(img)) return()
      ctx$flags <- tryCatch(unflag_image(p, img), error = function(e) {
        shiny::showNotification(conditionMessage(e), type = "error")
        ctx$flags
      })
    })

    output$unlinked <- shiny::renderUI({
      if (is.null(ctx$project)) return(NULL)
      n <- length(setdiff(all_images(), linked()))
      n_unmeasured <- if (kind == "annotate") length(setdiff(linked(), measured())) else 0
      hidden <- function(n, what) sprintf("%d image%s %s %s hidden. ", n, if (n > 1) "s" else "",
                                          what, if (n > 1) "are" else "is")
      htmltools::tagList(
        if (n) htmltools::div(
          class = "alert alert-warning py-2 small mt-2 mb-0",
          hidden(n, "not linked to a fish"),
          shiny::actionLink(session$ns("to_link"), "Link them")
        ),
        if (n_unmeasured) htmltools::div(
          class = "alert alert-info py-2 small mt-2 mb-0",
          hidden(n_unmeasured, "not measured yet"),
          shiny::actionLink(session$ns("to_measure"), "Measure them")
        )
      )
    })
    shiny::observeEvent(input$to_measure, {
      bslib::nav_select("main", "measure", session = session$rootScope())
    })
    shiny::observeEvent(input$to_link, {
      bslib::nav_select("main", "link", session = session$rootScope())
    })

    # Who is reading which project, with a link back to the Project tab.
    output$context <- shiny::renderUI({
      p <- ctx$project
      r <- ctx$reader
      go_project <- shiny::actionLink(session$ns("to_project"), "change")
      if (is.null(p)) {
        return(htmltools::div(class = "alert alert-warning py-2 small",
                              "No project open. ", go_project))
      }
      htmltools::div(
        class = paste("small mb-2", if (is.null(r)) "alert alert-warning py-2"),
        htmltools::div(htmltools::strong(p$name)),
        if (is.null(r)) "No reader chosen. " else paste("Reader:", r, "\u00b7 "),
        go_project
      )
    })
    shiny::observeEvent(input$to_project, {
      bslib::nav_select("main", "project", session = session$rootScope())
    })

    list(go = go)
  })
}
