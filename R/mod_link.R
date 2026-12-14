# Link tab: link every image to a fish in metadata.csv before it can be
# annotated. Image list, preview, link form, suggestions from file names, and
# the fish metadata table.

status_labels <- c(
  "not linked" = "warning", "unknown fish" = "danger",
  "missing image" = "danger", "linked" = "success"
)

mod_link_ui <- function(id) {
  ns <- shiny::NS(id)
  htmltools::div(
    class = "container-fluid pt-3",
    htmltools::div(
      class = "d-flex flex-wrap align-items-center gap-2 mb-3",
      shiny::uiOutput(ns("summary"), inline = TRUE),
      htmltools::div(
        class = "ms-auto d-flex gap-2",
        shiny::actionButton(ns("suggest"), "Suggest links from file names\u2026",
                            icon = shiny::icon("wand-magic-sparkles")),
        shiny::actionButton(ns("reload"), "Reload", icon = shiny::icon("rotate"),
                            title = "Re-read metadata.csv and the images folder")
      )
    ),
    bslib::layout_columns(
      col_widths = c(4, 5, 3),
      bslib::card(
        full_screen = FALSE,
        bslib::card_header(shiny::icon("images"), "Images"),
        bslib::card_body(
          shiny::radioButtons(ns("filter"), NULL, inline = TRUE,
                              choices = c("Not linked" = "todo", "Problems" = "problems",
                                          "All" = "all")),
          shiny::uiOutput(ns("fish_filter")),
          DT::DTOutput(ns("images"))
        )
      ),
      bslib::card(
        bslib::card_header(shiny::uiOutput(ns("preview_title"), inline = TRUE)),
        bslib::card_body(class = "text-center", shiny::uiOutput(ns("preview")))
      ),
      bslib::card(
        bslib::card_header(shiny::icon("link"), "Link to fish"),
        bslib::card_body(shiny::uiOutput(ns("form")))
      )
    ),
    bslib::card(
      bslib::card_header(shiny::icon("fish"), "Fish in metadata.csv",
                         htmltools::span(class = "small text-muted ms-2",
                                         "Click a fish to list its images.")),
      DT::DTOutput(ns("fish"))
    )
  )
}

mod_link_server <- function(id, ctx) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    notify <- function(msg, type = "warning") shiny::showNotification(msg, type = type)
    sel <- shiny::reactiveVal(NULL)       # selected image
    fish_only <- shiny::reactiveVal(NULL) # list only this fish's images

    metadata <- shiny::reactive({
      ctx$metadata %||% data.frame(fish_id = character(), stringsAsFactors = FALSE)
    })

    readings <- shiny::reactive({
      ctx$readings_rev
      ctx$status_rev
      p <- ctx$project
      if (is.null(p)) list() else load_readings(p$readings)
    })

    status <- shiny::reactive({
      ctx$images_rev
      p <- ctx$project
      if (is.null(p) || is.null(ctx$links)) return(NULL)
      image_status(p, links = ctx$links, metadata = metadata(), readings = readings())
    })

    shown <- shiny::reactive({
      st <- status()
      if (is.null(st)) return(NULL)
      f <- fish_only()
      if (!is.null(f)) return(st[st$fish_id %in% f, , drop = FALSE])
      switch(input$filter,
             todo = st[st$status == "not linked", , drop = FALSE],
             problems = st[st$status %in% c("unknown fish", "missing image"), , drop = FALSE],
             st)
    })

    # Arriving from the Annotate tab's "change" link.
    shiny::observeEvent(ctx$link_focus, {
      fish_only(NULL)
      shiny::updateRadioButtons(session, "filter", selected = "all")
      sel(ctx$link_focus)
      ctx$link_focus <- NULL
    })

    # Keep a sensible selection as the list changes.
    shiny::observe({
      s <- shown()
      cur <- shiny::isolate(sel())
      if (is.null(s) || !nrow(s)) return()
      if (is.null(cur) || !cur %in% s$image) sel(s$image[1])
    })

    output$summary <- shiny::renderUI({
      st <- status()
      if (is.null(st)) return(htmltools::span(class = "text-muted", "Open a project first."))
      n <- table(factor(st$status, levels = names(status_labels)))
      htmltools::tagList(lapply(names(n)[n > 0], function(k) {
        htmltools::span(class = paste0("badge fs-6 me-1 text-bg-", status_labels[[k]]),
                        sprintf("%d %s", n[[k]], k))
      }))
    })

    output$fish_filter <- shiny::renderUI({
      f <- fish_only()
      if (is.null(f)) return(NULL)
      htmltools::div(class = "small mb-2",
                     "Showing images of fish ", htmltools::strong(f), " \u00b7 ",
                     shiny::actionLink(ns("clear_fish"), "show all"))
    })
    shiny::observeEvent(input$clear_fish, fish_only(NULL))
    shiny::observeEvent(input$filter, fish_only(NULL), ignoreInit = TRUE)

    output$images <- DT::renderDT({
      s <- shown()
      shiny::req(s)
      badge <- sprintf('<span class="badge text-bg-%s">%s</span>',
                       status_labels[s$status], s$status)
      d <- data.frame(image = htmltools::htmlEscape(s$image), status = badge,
                      fish = htmltools::htmlEscape(ifelse(is.na(s$fish_id), "", s$fish_id)),
                      stringsAsFactors = FALSE)
      pre <- match(shiny::isolate(sel()), s$image)
      DT::datatable(
        d, rownames = FALSE, escape = FALSE,
        selection = list(mode = "single", selected = if (!is.na(pre)) pre, target = "row"),
        options = list(dom = "ftp", pageLength = 12, ordering = TRUE,
                       language = list(emptyTable = switch(
                         shiny::isolate(input$filter),
                         todo = "Every image is linked.", problems = "No problems found.",
                         "No images.")),
                       displayStart = if (!is.na(pre)) (pre - 1) %/% 12 * 12 else 0)
      )
    })
    proxy <- DT::dataTableProxy("images")
    shiny::observeEvent(input$images_rows_selected, {
      s <- shown()
      i <- input$images_rows_selected
      if (length(i) && !is.null(s) && i <= nrow(s)) sel(s$image[i])
    })
    shiny::observeEvent(sel(), {
      s <- shown()
      i <- match(sel(), s$image)
      if (!is.na(i) && !identical(input$images_rows_selected, i)) DT::selectRows(proxy, i)
    })

    current <- shiny::reactive({
      st <- status()
      img <- sel()
      if (is.null(st) || is.null(img)) return(NULL)
      r <- st[st$image == img, , drop = FALSE]
      if (nrow(r)) as.list(r[1, ]) else NULL
    })

    output$preview_title <- shiny::renderUI({
      cur <- current()
      htmltools::tagList(shiny::icon("image"), if (is.null(cur)) "Preview" else cur$image)
    })

    output$preview <- shiny::renderUI({
      cur <- current()
      if (is.null(cur)) return(htmltools::p(class = "text-muted", "Choose an image."))
      if (cur$status == "missing image") {
        return(htmltools::p(class = "text-danger",
                            "This image is linked but no longer in the images folder."))
      }
      src <- tryCatch(image_src(ctx, cur$image), error = function(e) NULL)
      if (is.null(src)) return(htmltools::p(class = "text-danger", "Could not display this image."))
      htmltools::img(src = src, alt = cur$image,
                     style = "max-width: 100%; max-height: 62vh; object-fit: contain;")
    })

    output$form <- shiny::renderUI({
      cur <- current()
      md <- metadata()
      if (is.null(ctx$project)) return(NULL)
      if (!nrow(md)) {
        return(htmltools::div(
          class = "alert alert-warning small",
          "There are no fish in ", htmltools::code("metadata.csv"), ". Add them there ",
          "(a fish_id column is required) and press Reload."
        ))
      }
      if (is.null(cur)) return(htmltools::p(class = "text-muted", "Choose an image."))
      linked <- !is.na(cur$fish_id)
      # For an image not yet linked, start from what its file name suggests.
      guess <- if (!linked) suggest_links(cur$image, md$fish_id) else NULL
      fish <- if (linked) cur$fish_id else guess$fish_id
      otolith <- if (linked) cur$otolith else guess$otolith
      prep <- if (linked) cur$preparation else guess$preparation
      htmltools::tagList(
        shiny::selectizeInput(
          ns("fish_id"), "Fish", width = "100%",
          choices = c("", fish_choices(md)),
          selected = if (!is.na(fish) && fish %in% md$fish_id) fish else "",
          options = list(placeholder = "Search fish ID, species\u2026")
        ),
        shiny::uiOutput(ns("fish_details")),
        shiny::radioButtons(ns("otolith"), "Otolith", choices = otolith_choices, inline = TRUE,
                            selected = otolith %|NA|% "unknown"),
        shiny::radioButtons(ns("preparation"), "Preparation", choices = preparation_choices,
                            inline = TRUE, selected = prep %|NA|% "whole"),
        if (!linked && !is.na(fish)) {
          htmltools::div(class = "small text-muted mb-2",
                         shiny::icon("wand-magic-sparkles"), "Suggested from the file name; check before linking.")
        },
        if (cur$n_readings > 0) {
          htmltools::div(class = "small text-muted mb-2",
            sprintf("This image has %d reading(s). Changing the link updates them too.",
                    cur$n_readings))
        },
        if (cur$status == "unknown fish") {
          htmltools::div(class = "alert alert-danger py-2 small",
            sprintf("Linked to fish %s, which is not in metadata.csv. Choose the right fish.",
                    cur$fish_id))
        },
        htmltools::div(
          class = "d-flex gap-2",
          shiny::actionButton(ns("save"), if (linked) "Save link" else "Link image",
                              icon = shiny::icon("link"), class = "btn-primary"),
          if (linked) {
            shiny::actionButton(ns("unlink"), "Unlink", icon = shiny::icon("link-slash"),
                                class = "btn-outline-danger ms-auto",
                                title = if (cur$n_readings > 0)
                                  "Images with readings can't be unlinked; relink instead.") |>
              disable_if(cur$n_readings > 0)
          }
        )
      )
    })

    output$fish_details <- shiny::renderUI({
      f <- input$fish_id
      md <- metadata()
      if (is.null(f) || !nzchar(f)) return(NULL)
      row <- md[md$fish_id == f, setdiff(names(md), "fish_id"), drop = FALSE]
      if (!nrow(row)) return(NULL)
      vals <- vapply(row[1, , drop = FALSE], function(v) as.character(v), "")
      vals <- vals[!is.na(vals) & nzchar(vals)]
      if (!length(vals)) return(NULL)
      htmltools::tags$dl(
        class = "pn-fish small mb-3 row g-0",
        lapply(names(vals), function(k) htmltools::tagList(
          htmltools::tags$dt(class = "col-5 fw-normal text-muted", k),
          htmltools::tags$dd(class = "col-7 mb-0", vals[[k]])
        ))
      )
    })

    changed <- function(n_readings = 0) {
      ctx$links <- read_links(ctx$project)
      ctx$status_rev <- (ctx$status_rev %||% 0) + 1
      if (n_readings > 0) ctx$readings_rev <- (ctx$readings_rev %||% 0) + 1
    }

    shiny::observeEvent(input$save, {
      cur <- current()
      shiny::req(cur)
      if (!nzchar(input$fish_id %||% "")) return(notify("Choose a fish from the list."))
      before <- shown()$image
      ok <- tryCatch({
        link_image(ctx$project, cur$image, input$fish_id, input$otolith, input$preparation,
                   linked_by = ctx$reader %||% computer_user())
        TRUE
      }, error = function(e) { notify(conditionMessage(e), "error"); FALSE })
      if (!ok) return()
      # When working through the "Not linked" list, move on to the next image.
      i <- match(cur$image, before)
      if (input$filter != "all" && is.null(fish_only()) && !is.na(i) && length(before) > 1) {
        nxt <- before[-i]
        sel(nxt[min(i, length(nxt))])
      }
      changed(cur$n_readings)
      shiny::showNotification(sprintf("Linked %s to fish %s.", cur$image, input$fish_id),
                              duration = 3)
    })

    shiny::observeEvent(input$unlink, {
      cur <- current()
      shiny::req(cur)
      ok <- tryCatch({ unlink_image(ctx$project, cur$image); TRUE },
                     error = function(e) { notify(conditionMessage(e), "error"); FALSE })
      if (ok) changed()
    })

    shiny::observeEvent(input$reload, {
      p <- ctx$project
      shiny::req(p)
      ctx$metadata <- tryCatch(read_metadata(p), error = function(e) {
        notify(conditionMessage(e), "error"); NULL
      })
      ctx$links <- read_links(p)
      ctx$images_rev <- (ctx$images_rev %||% 0) + 1
      shiny::showNotification("Reloaded metadata and images.", duration = 3)
    })

    # Suggestions from file names ----------------------------------------------
    suggestions <- shiny::reactiveVal(NULL)

    shiny::observeEvent(input$suggest, {
      st <- status()
      shiny::req(st)
      todo <- st$image[st$status %in% c("not linked", "unknown fish")]
      if (!length(todo)) return(shiny::showNotification("Every image is already linked."))
      sg <- suggest_links(todo, metadata()$fish_id)
      suggestions(sg)
      found <- which(!is.na(sg$fish_id))
      shiny::showModal(shiny::modalDialog(
        title = "Suggested links from file names", size = "xl", easyClose = TRUE,
        htmltools::p(
          sprintf("A fish was found in %d of %d file names. ", length(found), nrow(sg)),
          "Rows with a fish are ticked; untick any that are wrong, then press Link. ",
          "Images you don't link stay in the Not linked list to do by hand."
        ),
        DT::DTOutput(ns("suggest_table")),
        footer = htmltools::tagList(
          shiny::modalButton("Cancel"),
          shiny::uiOutput(ns("suggest_go"), inline = TRUE)
        )
      ))
    })

    output$suggest_table <- DT::renderDT({
      sg <- suggestions()
      shiny::req(sg)
      DT::datatable(
        sg, rownames = FALSE,
        colnames = c("Image", "Fish", "Otolith", "Preparation", "Note"),
        selection = list(mode = "multiple", selected = which(!is.na(sg$fish_id))),
        options = list(dom = "ftp", pageLength = 15)
      )
    })

    picked <- shiny::reactive({
      sg <- suggestions()
      i <- input$suggest_table_rows_selected
      if (is.null(sg) || !length(i)) return(sg[0, , drop = FALSE])
      sg <- sg[i, , drop = FALSE]
      sg[!is.na(sg$fish_id), , drop = FALSE]
    })

    output$suggest_go <- shiny::renderUI({
      n <- nrow(picked())
      shiny::actionButton(ns("suggest_ok"), sprintf("Link %d image%s", n, if (n == 1) "" else "s"),
                          icon = shiny::icon("link"), class = "btn-primary") |>
      disable_if(n == 0)
    })

    shiny::observeEvent(input$suggest_ok, {
      pk <- picked()
      shiny::req(nrow(pk))
      st <- status()
      ok <- tryCatch({
        link_images(ctx$project, pk[, c("image", "fish_id", "otolith", "preparation")],
                    linked_by = ctx$reader %||% computer_user())
        TRUE
      }, error = function(e) { notify(conditionMessage(e), "error"); FALSE })
      if (!ok) return()
      shiny::removeModal()
      changed(sum(st$n_readings[st$image %in% pk$image]))
      shiny::showNotification(sprintf("Linked %d images.", nrow(pk)), duration = 4)
    })

    # Fish table ------------------------------------------------------------------
    fish_table <- shiny::reactive({
      md <- metadata()
      st <- status()
      if (is.null(st)) return(NULL)
      ok <- st[st$status == "linked", , drop = FALSE]
      md$images <- vapply(md$fish_id, function(f) sum(ok$fish_id == f), integer(1))
      md$readings <- vapply(md$fish_id, function(f) sum(ok$n_readings[ok$fish_id == f]), integer(1))
      front <- c("fish_id", "images", "readings")
      md[, c(front, setdiff(names(md), front)), drop = FALSE]
    })

    output$fish <- DT::renderDT({
      f <- fish_table()
      shiny::req(f)
      DT::datatable(f, rownames = FALSE, filter = "top", selection = "single",
                    options = list(pageLength = 10, scrollX = TRUE))
    })

    shiny::observeEvent(input$fish_rows_selected, {
      f <- fish_table()
      i <- input$fish_rows_selected
      if (length(i) && !is.null(f)) fish_only(f$fish_id[i])
    })
  })
}

# Labels for the fish lookup: ID plus species, length and capture date.
fish_choices <- function(md) {
  if (is.null(md) || !nrow(md)) return(character())
  extra <- function(col, suffix = "") {
    if (!col %in% names(md)) return("")
    v <- md[[col]]
    ifelse(is.na(v) | !nzchar(as.character(v)), "", paste0(" \u00b7 ", v, suffix))
  }
  stats::setNames(md$fish_id, paste0(md$fish_id, extra("species"), extra("length_mm", " mm"),
                                     extra("capture_date")))
}

# URL the browser can load an image from; TIFFs are converted to PNG first.
image_src <- function(ctx, img) {
  path <- file.path(ctx$project$images, img)
  if (needs_conversion(img)) {
    paste0(ctx$cache_prefix, "/",
           utils::URLencode(convert_for_browser(path, ctx$cache_dir), reserved = TRUE))
  } else {
    parts <- strsplit(img, "/", fixed = TRUE)[[1]]
    paste0(ctx$img_prefix, "/",
           paste(vapply(parts, utils::URLencode, "", reserved = TRUE), collapse = "/"))
  }
}

# Disable a button (works whatever the shiny version).
disable_if <- function(tag, condition) {
  if (isTRUE(condition)) htmltools::tagAppendAttributes(tag, disabled = NA) else tag
}
