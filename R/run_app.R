#' Run the protonibea app
#'
#' @param project Path to a project folder (see [create_project()]). If
#'   omitted, the project used last on this computer is opened.
#' @param reader Reader ID to select at start-up.
#' @param launch.browser Open the app in a web browser?
#' @param port Port to run on; `NULL` picks one.
#' @param ... Passed to [shiny::runApp()].
#' @examples
#' \dontrun{
#' # Try the app with synthetic example images
#' run_app(example_project())
#' }
#' @export
run_app <- function(project = NULL, reader = NULL, launch.browser = TRUE, port = NULL, ...) {
  config <- list(project = project, reader = reader)
  if (!is.null(project) && !is_project(project)) {
    stop("'", project, "' is not a protonibea project. Create one with create_project().",
         call. = FALSE)
  }
  app <- shiny::shinyApp(ui = app_ui(config), server = app_server(config))
  shiny::runApp(app, launch.browser = launch.browser, port = port, ...)
}

#' The protonibea app object
#'
#' For deployment, or for running with `shiny::runApp()` yourself.
#' @inheritParams run_app
#' @export
protonibea_app <- function(project = NULL, reader = NULL) {
  config <- list(project = project, reader = reader)
  shiny::shinyApp(ui = app_ui(config), server = app_server(config))
}
