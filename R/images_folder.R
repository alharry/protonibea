# Where a project's images are -----------------------------------------------------
#
# Images are only read, so they can stay where they are (often many GB) and
# the project just points at them. protonibea.json's `images_folder` holds the
# folder, relative to the project when the two share a parent (so it still
# works when the project is synced to another computer), else absolute. A
# computer that sees the folder at a different path (another drive letter,
# another user's OneDrive) keeps its own path in its settings.

#' Point a project at its images
#'
#' Images can be kept anywhere: the app never changes them, so there is no
#' need to copy them into the project. Image names in links, readings and
#' measurements are paths within the images folder, so they stay valid as
#' long as the new folder has the same layout.
#'
#' @param project A project from [open_project()].
#' @param path The folder holding the images, or `NULL` for the project's own
#'   `images/` folder.
#' @param this_computer If `TRUE`, the folder is used on this computer only
#'   (for when the shared setting points somewhere this computer can't
#'   reach, e.g. another drive letter); other computers are unaffected.
#' @return `set_images_folder()`: the project, reopened, invisibly.
#'   `images_folder_setting()`: the folder as stored in the project and
#'   whether this computer has its own path.
#' @export
set_images_folder <- function(project, path, this_computer = FALSE) {
  root <- project$root
  if (!is.null(path)) {
    path <- normalizePath(path.expand(path), winslash = "/", mustWork = FALSE)
    if (!dir.exists(path)) stop("'", path, "' is not a folder.", call. = FALSE)
    if (same_path(path, file.path(root, "images"))) path <- NULL
  }
  if (this_computer) {
    if (is.null(path)) stop("Choose a folder to use on this computer.", call. = FALSE)
    set_local_images_folder(root, path)
  } else {
    set_local_images_folder(root, NULL)
    update_project_config(project, images_folder = if (!is.null(path)) relative_to(path, root))
  }
  invisible(open_project(root))
}

#' @rdname set_images_folder
#' @export
images_folder_setting <- function(project) {
  cfg <- jsonlite::fromJSON(file.path(project$root, "protonibea.json"))
  list(shared = cfg$images_folder %||% NA_character_,
       this_computer = local_images_folder(project$root) %||% NA_character_)
}

resolve_images_folder <- function(root, setting) {
  local <- local_images_folder(root)
  if (!is.null(local) && dir.exists(local)) return(list(path = local, external = TRUE))
  if (is.null(setting) || !nzchar(setting)) {
    return(list(path = file.path(root, "images"), external = FALSE))
  }
  path <- if (is_absolute_path(setting)) setting else file.path(root, setting)
  path <- collapse_dots(normalizePath(path, winslash = "/", mustWork = FALSE))
  list(path = path, external = !same_path(path, file.path(root, "images")))
}

local_images_folder <- function(root) {
  read_settings()$images_folders[[normalize_key(root)]]
}

set_local_images_folder <- function(root, path) {
  s <- read_settings()
  folders <- s$images_folders %||% list()
  folders[[normalize_key(root)]] <- path
  s$images_folders <- if (length(folders)) folders else NULL
  dir.create(dirname(settings_path()), recursive = TRUE, showWarnings = FALSE)
  writeLines(jsonlite::toJSON(s, auto_unbox = TRUE, pretty = TRUE, null = "null"),
             settings_path())
}

# Remove "." and "dir/.." from a path; normalizePath() leaves them in a
# path that doesn't exist, which is when the path is shown to the user.
collapse_dots <- function(path) {
  parts <- strsplit(path, "/", fixed = TRUE)[[1]]
  out <- character()
  for (x in parts) {
    if (x == ".") next
    if (x == ".." && length(out) > 1 && out[length(out)] != "..") {
      out <- out[-length(out)]
    } else {
      out <- c(out, x)
    }
  }
  paste(out, collapse = "/")
}

normalize_key <- function(path) normalizePath(path, winslash = "/", mustWork = FALSE)

is_absolute_path <- function(x) grepl("^(/|~|[A-Za-z]:|\\\\\\\\|//)", x)

same_path <- function(a, b) {
  identical(normalize_key(a), normalize_key(b))
}

# `path` relative to `root` if they share a folder below the top of the
# drive, e.g. "../photos/barra"; otherwise `path` unchanged.
relative_to <- function(path, root) {
  split <- function(x) strsplit(normalize_key(x), "/", fixed = TRUE)[[1]]
  a <- split(path)
  b <- split(root)
  n <- 0
  while (n < min(length(a), length(b)) && identical(a[n + 1], b[n + 1])) n <- n + 1
  # Sharing only the drive or the users folder (e.g. "/", "C:", "/Users")
  # is not enough: such paths rarely line up on another computer.
  shared <- a[seq_len(n)]
  shared <- shared[nzchar(shared) & !grepl("^[A-Za-z]:$", shared)]
  if (length(shared) && shared[1] %in% c("Users", "home", "Volumes", "mnt", "media")) {
    shared <- shared[-1]
  }
  if (!length(shared)) return(normalize_key(path))
  up <- rep("..", length(b) - n)
  rel <- paste(c(up, a[-seq_len(n)]), collapse = "/")
  if (!nzchar(rel)) "." else rel
}
