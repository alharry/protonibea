# Helpers for the in-app folder browser (used to open and create projects).
# The app runs on the user's own computer, so the server's file system is
# their file system.

# Sub-folders of `path`, hidden ones excluded, with whether each is a
# protonibea project.
list_subdirs <- function(path, max = 500) {
  dirs <- tryCatch(list.dirs(path, recursive = FALSE, full.names = TRUE),
                   error = function(e) character())
  dirs <- dirs[!startsWith(basename(dirs), ".")]
  dirs <- dirs[order(tolower(basename(dirs)))]
  if (length(dirs) > max) dirs <- dirs[seq_len(max)]
  data.frame(
    name = basename(dirs),
    path = dirs,
    is_project = vapply(dirs, is_project, logical(1), USE.NAMES = FALSE),
    stringsAsFactors = FALSE
  )
}

# Common starting places: home, Desktop, Documents and cloud-synced folders
# such as OneDrive.
quick_locations <- function() {
  home <- normalizePath("~", winslash = "/", mustWork = FALSE)
  out <- c(Home = home, Desktop = file.path(home, "Desktop"),
           Documents = file.path(home, "Documents"))
  cloud <- c(
    list.dirs(file.path(home, "Library", "CloudStorage"), recursive = FALSE), # macOS
    Sys.glob(file.path(home, "OneDrive*"))                                    # Windows
  )
  if (length(cloud)) {
    lab <- sub("^OneDrive-", "OneDrive \u2013 ", basename(cloud))
    lab <- ifelse(nchar(lab) > 32, paste0(substr(lab, 1, 31), "\u2026"), lab)
    out <- c(out, stats::setNames(cloud, lab))
  }
  out <- out[dir.exists(out)]
  out[!duplicated(out)]
}

# A folder-name for a new project: no path separators or characters that are
# awkward in folder names.
valid_project_name <- function(name) {
  nzchar(name) && !grepl("[/\\\\:*?\"<>|]", name) && !name %in% c(".", "..")
}

# Body of a folder-browser dialog: quick locations, the current folder with
# an "up" button, and its sub-folders. Clicking a folder sets
# input[[nav_id]]; "up" is input[[up_id]]. `badge(path)` and
# `sub_badge(path)` may return a tag to show beside the current folder and
# each sub-folder.
folder_browser_body <- function(dir, ns, nav_id = "fb_nav", up_id = "fb_up",
                                badge = function(path) NULL,
                                sub_badge = function(path) NULL, height = "40vh") {
  subs <- list_subdirs(dir)
  quick <- quick_locations()
  nav_button <- function(path, ..., class = "") {
    htmltools::tags$button(
      type = "button", class = class, `data-path` = path,
      onclick = sprintf("Shiny.setInputValue('%s', this.dataset.path, {priority: 'event'})",
                        ns(nav_id)),
      ...
    )
  }
  items <- lapply(seq_len(nrow(subs)), function(i) {
    nav_button(
      subs$path[i],
      class = "list-group-item list-group-item-action d-flex align-items-center gap-2 py-1",
      shiny::icon("folder", class = "text-warning"), subs$name[i],
      htmltools::span(class = "ms-auto", sub_badge(subs$path[i]))
    )
  })
  htmltools::tagList(
    htmltools::div(
      class = "d-flex flex-wrap gap-1 mb-2",
      lapply(names(quick), function(nm) {
        nav_button(quick[[nm]], class = "btn btn-sm btn-outline-secondary",
                   shiny::icon(if (nm == "Home") "house" else "folder"), nm)
      })
    ),
    htmltools::div(
      class = "d-flex align-items-center gap-2 mb-2",
      shiny::actionButton(ns(up_id), NULL, icon = shiny::icon("arrow-up"),
                          class = "btn-sm", title = "Up one folder") |>
        disable_if(dirname(dir) == dir),
      htmltools::tags$code(class = "small text-break", dir),
      badge(dir)
    ),
    htmltools::div(
      class = "list-group", style = sprintf("max-height: %s; overflow-y: auto;", height),
      if (length(items)) items else
        htmltools::div(class = "list-group-item text-muted small", "No sub-folders")
    )
  )
}

# Image files in a folder and its sub-folders, as paths relative to it.
# Gives up (returns NULL) after `max_dirs` folders, so browsing past e.g. the
# home folder stays quick.
folder_images <- function(dir, max_dirs = 300) {
  todo <- ""
  out <- character()
  seen <- 0
  while (length(todo)) {
    rel <- todo[1]
    todo <- todo[-1]
    seen <- seen + 1
    if (seen > max_dirs) return(NULL)
    full <- if (nzchar(rel)) file.path(dir, rel) else dir
    entries <- tryCatch(list.files(full, all.files = FALSE, no.. = TRUE),
                        error = function(e) character())
    is_dir <- dir.exists(file.path(full, entries))
    paths <- if (nzchar(rel)) file.path(rel, entries) else entries
    out <- c(out, paths[!is_dir & tolower(tools::file_ext(entries)) %in% image_extensions])
    todo <- c(todo, paths[is_dir & !startsWith(entries, ".")])
  }
  sort(out)
}
