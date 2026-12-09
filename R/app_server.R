app_server <- function(config) {
  function(input, output, session) {
    ctx <- shiny::reactiveValues(
      project = NULL, metadata = NULL, readers = NULL,
      links = read_links(list(links = "")), # empty table until a project opens
      reader = NULL, image = NULL,
      img_prefix = NULL, cache_prefix = NULL, cache_dir = NULL,
      images_rev = 0, status_rev = 0, readings_rev = 0
    )
    mod_project_server("project", ctx, config)
    nav <- mod_images_server("images", ctx)
    annotate <- mod_annotate_server("annotate", ctx, nav)
    mod_data_server("data", ctx)

    shiny::observeEvent(input$quit, {
      annotate$flush_pending()
      session$sendCustomMessage("pn-quit", list())
      session$onFlushed(function() shiny::stopApp(), once = TRUE)
    })
  }
}
