# Image list and navigation (sidebar).

mod_images_ui <- function(id) {
  ns <- shiny::NS(id)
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
    shiny::checkboxInput(ns("todo_only"), "Skip images I have read", FALSE),
    htmltools::div(class = "pn-status", shiny::textOutput(ns("progress"))),
    htmltools::div(class = "pn-status small mt-1", "\u2713 read by you \u00b7 \u25cb not read yet"),
    shiny::uiOutput(ns("unlinked"))
  )
}

mod_images_server <- function(id, ctx) {
  shiny::moduleServer(id, function(input, output, session) {

    all_images <- shiny::reactive({
      ctx$images_rev
      p <- ctx$project
      if (is.null(p)) character() else project_images(p)
    })

    # Only images linked to a fish in the metadata can be annotated.
    images <- shiny::reactive({
      imgs <- all_images()
      lk <- ctx$links
      md <- ctx$metadata
      if (is.null(lk) || is.null(md)) return(character())
      ok <- lk$image[lk$fish_id %in% md$fish_id]
      imgs[imgs %in% ok]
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
      ifelse(imgs %in% read_by_me(), "\u2713", "\u25cb")
    })

    # The list is searched on the server, so large projects stay quick.
    show_image <- function(selected) {
      imgs <- images()
      shiny::updateSelectizeInput(
        session, "image", choices = stats::setNames(imgs, paste(status(), imgs)),
        selected = selected, server = TRUE,
        options = list(placeholder = if (length(imgs)) "Choose image" else "No linked images yet")
      )
    }

    shiny::observe({
      imgs <- images()
      status()
      current <- shiny::isolate(input$image)
      show_image(if (!is.null(current) && current %in% imgs) current
                 else if (length(imgs)) imgs[1] else character())
    })

    shiny::observeEvent(input$image, {
      ctx$image <- if (nzchar(input$image %||% "")) input$image else NULL
    }, ignoreNULL = FALSE)

    go <- function(delta) {
      imgs <- images()
      if (!length(imgs)) return(invisible())
      i <- match(input$image, imgs)
      if (is.na(i)) i <- 0
      skip <- isTRUE(input$todo_only)
      done <- read_by_me()
      for (k in seq_along(imgs)) {
        j <- ((i - 1 + delta * k) %% length(imgs)) + 1
        if (!skip || !imgs[j] %in% done) {
          show_image(imgs[j])
          return(invisible())
        }
      }
      shiny::showNotification("You have read every image.")
    }

    shiny::observeEvent(input$prev, go(-1))
    shiny::observeEvent(input$next_, go(1))

    output$progress <- shiny::renderText({
      imgs <- images()
      if (!length(imgs)) return("")
      i <- match(input$image, imgs)
      sprintf("Image %s of %d \u00b7 %d read by you",
              if (is.na(i)) "-" else i, length(imgs), length(read_by_me()))
    })

    output$unlinked <- shiny::renderUI({
      n <- length(setdiff(all_images(), images()))
      if (!n || is.null(ctx$project)) return(NULL)
      htmltools::div(
        class = "alert alert-warning py-2 small mt-2 mb-0",
        sprintf("%d image%s not linked to a fish %s hidden. ", n, if (n > 1) "s" else "",
                if (n > 1) "are" else "is"),
        shiny::actionLink(session$ns("to_link"), "Link them")
      )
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
