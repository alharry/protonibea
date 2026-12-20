# Measurement chooser: a dialog for choosing a list of measurements from the
# catalogue plus names of your own, with the reference radius and which are
# required. Used by the Measure tab (a project's list) and the Species tab (a
# species' default list).
#
# mod_types_chooser_server() returns list(open = function(types, title,
# intro, on_save)). on_save(types) is called with the chosen list and
# returns TRUE to close the dialog.

mod_types_chooser_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    notify <- function(msg, type = "warning") shiny::showNotification(msg, type = type)

    # A pool of candidates (the catalogue plus the list's own), ticked or not.
    pool <- shiny::reactiveVal(NULL)
    ticks <- shiny::reactiveVal(character())
    chooser_open <- shiny::reactiveVal(FALSE)
    start <- shiny::reactiveVal(NULL) # the list the dialog opened with
    save_fn <- NULL
    groups <- c(section = "Sectioned otoliths", whole = "Whole otoliths",
                any = "Any preparation", own = "Your own")

    open <- function(types, title, intro = NULL, on_save) {
      cat <- measurement_catalogue()
      ty <- check_measurement_types(types)
      # The list's own wording (e.g. species-specific placement notes) wins.
      m <- match(cat$id, ty$id)
      hit <- !is.na(m)
      cat$label[hit] <- ty$label[m[hit]]
      cat$unit[hit] <- ty$unit[m[hit]]
      d <- ty$description[m[hit]]
      cat$description[hit] <- ifelse(is.na(d) | !nzchar(d), cat$description[hit], d)
      own <- ty[!ty$id %in% cat$id, , drop = FALSE]
      if (nrow(own)) {
        own$preparation <- "own"
        cat <- rbind(cat, own[, names(cat)])
      }
      save_fn <<- on_save
      pool(cat)
      ticks(ty$id)
      start(ty)
      chooser_open(TRUE)
      shiny::showModal(shiny::modalDialog(
        title = title, size = "l", easyClose = FALSE,
        htmltools::p(class = "small text-muted",
          intro, " Hover over a name for how to measure it. Removing a measurement ",
          "keeps values already taken; they come back if you tick it again."),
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
      ty <- shiny::isolate(start())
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
      if (is.null(ty) || is.null(save_fn)) return()
      if (isTRUE(save_fn(ty))) close_chooser()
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

    list(open = open)
  })
}
