app_server <- function(config) {
  function(input, output, session) {
    ctx <- shiny::reactiveValues(
      project = NULL, metadata = NULL, readers = NULL,
      links = read_links(list(links = "")), # empty table until a project opens
      reader = NULL, image = NULL, link_focus = NULL,
      measure_image = NULL, measurement_types = NULL, measurements = list(),
      species = NA_character_, species_rev = 0,
      flags = read_image_flags(list(flags = "")),
      img_prefix = NULL, cache_prefix = NULL, cache_dir = NULL,
      images_rev = 0, status_rev = 0, readings_rev = 0
    )
    mod_project_server("project", ctx, config)
    mod_link_server("link", ctx)
    mod_measure_server("measure", ctx)
    mod_species_server("species", ctx)
    nav <- mod_images_server("images", ctx)
    annotate <- mod_annotate_server("annotate", ctx, nav)
    mod_data_server("data", ctx)

    # Images the app last listed, to notice files added or removed since.
    known_images <- NULL
    shiny::observeEvent(list(ctx$project, ctx$images_rev), {
      p <- ctx$project
      known_images <<- if (is.null(p)) NULL else project_images(p)
    })

    # Whenever the user changes tab, pick up readings saved by other people
    # (e.g. in a shared folder) and images added to (or removed from) the images folder.
    shiny::observeEvent(input$main, {
      ctx$status_rev <- (ctx$status_rev %||% 0) + 1
      p <- ctx$project
      if (is.null(p)) return()
      # Measurements saved by other people in a shared folder.
      ms <- refresh_measurements(p$measurements, ctx$measurements)
      if (!identical(ms, ctx$measurements)) ctx$measurements <- ms
      fl <- read_image_flags(p)
      if (!identical(fl, ctx$flags)) ctx$flags <- fl
      imgs <- project_images(p)
      if (identical(imgs, known_images)) return()
      added <- setdiff(imgs, known_images)
      removed <- setdiff(known_images, imgs)
      known_images <<- imgs
      ctx$images_rev <- (ctx$images_rev %||% 0) + 1
      msg <- c(
        if (length(added)) sprintf("%d new image%s found", length(added),
                                   if (length(added) == 1) "" else "s"),
        if (length(removed)) sprintf("%d image%s no longer in the images folder", length(removed),
                                     if (length(removed) == 1) "" else "s")
      )
      if (length(added)) msg <- c(msg, "link new images on the Link tab")
      shiny::showNotification(paste0(paste(msg, collapse = "; "), "."), duration = 6)
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$quit, {
      saved <- tryCatch({
        annotate$flush_pending()
        TRUE
      }, error = function(e) {
        shiny::showNotification(
          paste0("Couldn't save the last changes, so protonibea is still running: ",
                 conditionMessage(e)),
          type = "error", duration = NULL)
        FALSE
      })
      if (!saved) {
        session$sendCustomMessage("pn-quit-failed", list())
        return()
      }
      session$sendCustomMessage("pn-quit", list())
      session$onFlushed(function() shiny::stopApp(), once = TRUE)
    })
  }
}
