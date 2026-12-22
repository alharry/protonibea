shortcut <- function(key, what) {
  htmltools::tags$div(htmltools::tags$kbd(key), " ", what)
}

app_ui <- function(config) {
  sidebar <- bslib::sidebar(
    width = 320,
    bslib::accordion(
      open = "Image",
      bslib::accordion_panel("Image", icon = shiny::icon("image"),
                             mod_images_ui("images")),
      bslib::accordion_panel("Display", icon = shiny::icon("sliders"),
                             mod_annotate_display_ui("annotate")),
      bslib::accordion_panel(
        "Keyboard shortcuts", icon = shiny::icon("keyboard"),
        htmltools::div(
          class = "pn-kbd small",
          shortcut("p", "pan"), shortcut("t", "transect"), shortcut("Enter / Esc", "finish transect"),
          shortcut("n", "new transect"),
          shortcut("a", "annulus"), shortcut("k", "check"),
          shortcut("z", "undo"), shortcut("f", "fit image"),
          shortcut("+ / \u2212", "zoom"),
          shortcut("l", "magnifier on / off (shift + scroll changes its zoom)"),
          shortcut("\u2190 / \u2192", "previous / next image"),
          htmltools::p(class = "mt-2 mb-0",
                       "Right-click or shift-click removes the nearest mark or vertex.")
        )
      )
    )
  )

  bslib::page_navbar(
    id = "main",
    title = "protonibea",
    window_title = "protonibea",
    theme = bslib::bs_theme(version = 5, preset = "shiny"),
    fillable = FALSE,
    bslib::nav_panel("Project", value = "project", icon = shiny::icon("house"),
                     mod_project_ui("project", config)),
    bslib::nav_panel("Species", value = "species", icon = shiny::icon("fish"),
                     mod_species_ui("species")),
    bslib::nav_panel("Link", value = "link", icon = shiny::icon("link"), mod_link_ui("link")),
    bslib::nav_panel("Measure", value = "measure", icon = shiny::icon("ruler"),
                     mod_measure_ui("measure")),
    bslib::nav_panel(
      "Annotate", value = "annotate", icon = shiny::icon("pen"),
      bslib::layout_sidebar(sidebar = sidebar, border = FALSE, fillable = FALSE,
                            mod_annotate_ui("annotate"))
    ),
    bslib::nav_panel("Data & export", value = "data", icon = shiny::icon("table"),
                     htmltools::div(class = "container-fluid pt-3", mod_data_ui("data"))),
    bslib::nav_spacer(),
    bslib::nav_item(
      shiny::actionButton("quit", "Quit", icon = shiny::icon("power-off"),
                          class = "btn-sm btn-outline-danger",
                          title = "Save any pending changes and stop the app")
    )
  )
}
