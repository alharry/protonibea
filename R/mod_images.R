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

    status <- shiny::reactive({
      imgs <- images()
      ifelse(imgs %in% done(), "\u2713", "\u25cb")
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
      sprintf("Image %s of %d \u00b7 %d %s",
              if (is.na(i)) "-" else i, length(imgs), length(done()), txt$done)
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
