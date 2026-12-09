# Project folders ---------------------------------------------------------------

metadata_template <- c("fish_id", "species", "length_mm", "length_type", "sex",
                       "capture_date", "location")
links_columns <- c("image", "fish_id", "otolith", "preparation", "linked_by", "linked_at")
otolith_choices <- c("left", "right", "unknown")
preparation_choices <- c("whole", "section", "other")

#' Create a protonibea project folder
#'
#' Creates the folder structure described in `DESIGN.md`, with template
#' `metadata.csv`, `readers.csv` and `image_links.csv` files. Existing files
#' are never overwritten.
#'
#' @param path Folder to create (or to add the structure to).
#' @param name Project name.
#' @return The project (see [open_project()]), invisibly.
#' @export
create_project <- function(path, name = basename(normalizePath(path, mustWork = FALSE))) {
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  for (d in c("images", "readings", "exports")) {
    dir.create(file.path(path, d), showWarnings = FALSE)
  }
  write_if_missing <- function(df, file) {
    f <- file.path(path, file)
    if (!file.exists(f)) utils::write.csv(df, f, row.names = FALSE, na = "")
  }
  empty_df <- function(cols) {
    stats::setNames(as.data.frame(rep(list(character()), length(cols))), cols)
  }
  write_if_missing(empty_df(metadata_template), "metadata.csv")
  write_if_missing(empty_df(c("reader_id", "name")), "readers.csv")
  write_if_missing(empty_df(links_columns), "image_links.csv")
  cfg <- file.path(path, "protonibea.json")
  if (!file.exists(cfg)) {
    writeLines(jsonlite::toJSON(list(
      name = name,
      schema_version = SCHEMA_VERSION,
      created = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
    ), auto_unbox = TRUE, pretty = TRUE), cfg)
  }
  invisible(open_project(path))
}

#' Is a folder a protonibea project?
#' @param path A folder.
#' @export
is_project <- function(path) {
  is.character(path) && length(path) == 1 && nzchar(path) &&
    file.exists(file.path(path, "protonibea.json"))
}

#' Open a protonibea project
#'
#' @param path Project folder.
#' @return A project: a list of paths (`root`, `images`, `readings`,
#'   `exports`, `metadata`, `readers`, `links`) and the project `name`.
#' @export
open_project <- function(path) {
  if (!is_project(path)) {
    stop("'", path, "' is not a protonibea project (no protonibea.json). ",
         "Use create_project() to set one up.", call. = FALSE)
  }
  root <- normalizePath(path)
  cfg <- jsonlite::fromJSON(file.path(root, "protonibea.json"))
  structure(list(
    root = root,
    name = cfg$name %||% basename(root),
    images = file.path(root, "images"),
    readings = file.path(root, "readings"),
    exports = file.path(root, "exports"),
    metadata = file.path(root, "metadata.csv"),
    readers = file.path(root, "readers.csv"),
    links = file.path(root, "image_links.csv")
  ), class = "protonibea_project")
}

#' @export
print.protonibea_project <- function(x, ...) {
  cat("<protonibea project> ", x$name, "\n  ", x$root, "\n", sep = "")
  invisible(x)
}

read_csv_chr <- function(path, cols = NULL) {
  if (!file.exists(path)) {
    df <- data.frame()
  } else {
    df <- utils::read.csv(path, colClasses = "character", check.names = FALSE,
                          na.strings = c("", "NA"), strip.white = TRUE)
  }
  for (c in setdiff(cols, names(df))) df[[c]] <- if (nrow(df)) NA_character_ else character()
  df
}

#' Fish metadata
#'
#' Reads `metadata.csv`. `fish_id` must be present and unique; `length_mm`
#' is converted to numbers. All other columns are kept as text.
#'
#' @param project A project from [open_project()].
#' @return A data frame with one row per fish.
#' @export
read_metadata <- function(project) {
  md <- read_csv_chr(project$metadata)
  if (!"fish_id" %in% names(md)) {
    stop("metadata.csv must have a 'fish_id' column.", call. = FALSE)
  }
  md <- md[!is.na(md$fish_id) & nzchar(md$fish_id), , drop = FALSE]
  dup <- unique(md$fish_id[duplicated(md$fish_id)])
  if (length(dup)) {
    stop("Duplicate fish_id in metadata.csv: ", paste(utils::head(dup, 10), collapse = ", "),
         call. = FALSE)
  }
  if ("length_mm" %in% names(md)) md$length_mm <- suppressWarnings(as.numeric(md$length_mm))
  rownames(md) <- NULL
  md
}

#' Readers
#'
#' @param project A project from [open_project()].
#' @param reader_id Short reader identifier, e.g. initials.
#' @param name Reader's full name.
#' @return `read_readers()` returns a data frame; `add_reader()` returns the
#'   updated data frame invisibly.
#' @export
read_readers <- function(project) {
  r <- read_csv_chr(project$readers, c("reader_id", "name"))
  r[!is.na(r$reader_id) & nzchar(r$reader_id), , drop = FALSE]
}

#' @rdname read_readers
#' @export
add_reader <- function(project, reader_id, name = "") {
  reader_id <- trimws(reader_id)
  if (!grepl("^[A-Za-z0-9_-]+$", reader_id)) {
    stop("Reader ID may contain only letters, numbers, '-' and '_'.", call. = FALSE)
  }
  r <- read_readers(project)
  if (tolower(reader_id) %in% tolower(r$reader_id)) {
    stop("Reader '", reader_id, "' already exists.", call. = FALSE)
  }
  r <- rbind(r[, c("reader_id", "name")], data.frame(reader_id = reader_id, name = name))
  utils::write.csv(r, project$readers, row.names = FALSE, na = "")
  invisible(r)
}

#' Images in a project
#'
#' @param project A project from [open_project()].
#' @return Image paths relative to the project's `images` folder.
#' @export
project_images <- function(project) {
  files <- list.files(project$images, recursive = TRUE)
  ext <- tolower(tools::file_ext(files))
  sort(files[ext %in% image_extensions])
}

#' Link images to fish
#'
#' Each image must be linked to a fish in the metadata before it is read.
#'
#' @param project A project from [open_project()].
#' @param image Image path relative to the `images` folder.
#' @param fish_id A `fish_id` from the metadata.
#' @param otolith `"left"`, `"right"` or `"unknown"`.
#' @param preparation `"whole"`, `"section"` or `"other"`.
#' @param linked_by Who made the link.
#' @return `read_links()` returns the links table; `link_image()` returns the
#'   updated table invisibly.
#' @export
read_links <- function(project) {
  l <- read_csv_chr(project$links, links_columns)
  l[!is.na(l$image), links_columns, drop = FALSE]
}

#' @rdname read_links
#' @export
link_image <- function(project, image, fish_id, otolith = "unknown",
                       preparation = "whole", linked_by = NA_character_) {
  md <- read_metadata(project)
  if (!fish_id %in% md$fish_id) {
    stop("Fish '", fish_id, "' is not in metadata.csv.", call. = FALSE)
  }
  otolith <- match.arg(otolith, otolith_choices)
  preparation <- match.arg(preparation, preparation_choices)
  l <- read_links(project)
  l <- l[l$image != image, , drop = FALSE]
  l <- rbind(l, data.frame(
    image = image, fish_id = fish_id, otolith = otolith, preparation = preparation,
    linked_by = linked_by, linked_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
  ))
  l <- l[order(l$image), , drop = FALSE]
  utils::write.csv(l, project$links, row.names = FALSE, na = "")
  invisible(l)
}

image_link <- function(links, image) {
  l <- links[links$image == image, , drop = FALSE]
  if (nrow(l) == 0) NULL else as.list(l[1, ])
}

#' Example project
#'
#' Copies a small example project with synthetic otolith images to a new
#' folder, so you can try the app without touching real data.
#'
#' @param path Where to put the copy. Defaults to a temporary folder.
#' @return The path to the example project.
#' @examples
#' \dontrun{
#' run_app(example_project())
#' }
#' @export
example_project <- function(path = file.path(tempdir(), "protonibea-example")) {
  src <- system.file("extdata", "example_project", package = "protonibea")
  if (!nzchar(src)) stop("Example project not found.", call. = FALSE)
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  file.copy(list.files(src, full.names = TRUE, all.files = FALSE), path, recursive = TRUE)
  create_project(path)
  path
}

#' Overview of a project's progress and data problems
#'
#' Counts fish, images, links and readings, summarises progress by reader and
#' by fish, and lists problems worth fixing: images not linked to a fish,
#' links to missing images or to fish not in the metadata, fish with no
#' images, and readings whose image is missing.
#'
#' @param project A project from [open_project()].
#' @param readings Readings to summarise; by default all readings in the
#'   project.
#' @return A list with `counts` (named integers), `readers` and `fish` (data
#'   frames) and `checks` (a named list of character vectors).
#' @export
project_overview <- function(project, readings = load_readings(project$readings)) {
  md <- tryCatch(read_metadata(project), error = function(e) NULL)
  links <- read_links(project)
  images <- project_images(project)
  readers <- read_readers(project)
  rs <- readings_table(readings)
  linked <- intersect(images, links$image)

  reader_ids <- union(readers$reader_id, rs$reader)
  by_reader <- data.frame(
    reader = reader_ids,
    name = readers$name[match(reader_ids, readers$reader_id)],
    images_read = vapply(reader_ids, function(r) length(unique(rs$image[rs$reader == r])),
                         integer(1)),
    aged = vapply(reader_ids, function(r) sum(rs$reader == r & !is.na(rs$age)), integer(1)),
    stringsAsFactors = FALSE, row.names = NULL
  )
  by_reader$percent_of_linked <- if (length(linked)) {
    round(100 * by_reader$images_read / length(linked))
  } else rep(NA_real_, nrow(by_reader))

  fish <- if (is.null(md)) data.frame(fish_id = character()) else md
  lk <- links[links$image %in% images, , drop = FALSE]
  fish$n_images <- vapply(fish$fish_id, function(f) sum(lk$fish_id == f), integer(1))
  fish$n_readings <- vapply(fish$fish_id, function(f) sum(rs$fish_id %in% f), integer(1))

  list(
    counts = c(
      fish = nrow(fish), images = length(images), linked = length(linked),
      readings = nrow(rs), readers = nrow(readers)
    ),
    readers = by_reader,
    fish = fish,
    checks = list(
      unlinked_images = setdiff(images, links$image),
      links_missing_image = setdiff(links$image, images),
      links_unknown_fish = if (is.null(md)) character() else
        unique(links$image[!links$fish_id %in% md$fish_id]),
      fish_without_images = setdiff(fish$fish_id, lk$fish_id),
      readings_missing_image = unique(setdiff(rs$image, images))
    )
  )
}
