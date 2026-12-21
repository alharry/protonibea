# Species -----------------------------------------------------------------------
#
# A species is a folder named by its ID, holding species.json (names,
# preparation, reading-axis notes) and measurement_types.csv (its default
# list of measurements). Built-in species ship in inst/species; a shared
# species folder (one per computer, e.g. on OneDrive) holds the team's own
# species and edited copies, which replace built-in ones with the same ID.
# See DESIGN.md ("Species tab").

SPECIES_SCHEMA_VERSION <- 1L

species_preparations <- c("Sectioned" = "section", "Whole" = "whole")

#' A species ID from a scientific name
#'
#' Lower case, with words joined by underscores: `"Lates calcarifer"` gives
#' `"lates_calcarifer"`.
#'
#' @param scientific_name A scientific name.
#' @export
species_id <- function(scientific_name) {
  x <- tolower(trimws(scientific_name))
  x <- gsub("[^a-z0-9]+", "_", x)
  gsub("^_+|_+$", "", x)
}

builtin_species_dir <- function() {
  getOption("protonibea.builtin_species", system.file("species", package = "protonibea"))
}

#' The shared species folder
#'
#' The folder where this computer's species edits are saved. It is set once
#' per computer and is usually a shared folder (e.g. on OneDrive) so that
#' everyone uses the same species defaults. `species_folder()` returns `NULL`
#' when none is set or the folder no longer exists.
#'
#' @param path A folder; created if it doesn't exist. `NULL` forgets the
#'   folder.
#' @export
species_folder <- function() {
  f <- getOption("protonibea.species_folder", read_settings()$species_folder)
  if (is.null(f) || !nzchar(f) || !dir.exists(f)) NULL else f
}

#' @rdname species_folder
#' @export
set_species_folder <- function(path) {
  if (is.null(path)) {
    write_settings(species_folder = NULL)
    return(invisible(NULL))
  }
  path <- path.expand(trimws(path))
  if (!dir.exists(path) && !dir.create(path, recursive = TRUE)) {
    stop("Could not create ", path, call. = FALSE)
  }
  path <- normalizePath(path, winslash = "/")
  write_settings(species_folder = path)
  invisible(path)
}

# Read one species folder; NULL if it isn't one.
read_species_dir <- function(dir, source) {
  f <- file.path(dir, "species.json")
  if (!file.exists(f)) return(NULL)
  s <- tryCatch(jsonlite::fromJSON(f), error = function(e) NULL)
  if (is.null(s)) return(NULL)
  types_path <- file.path(dir, "measurement_types.csv")
  types <- if (file.exists(types_path)) {
    tryCatch(check_measurement_types(read_csv_chr(types_path)), error = function(e) NULL)
  }
  check_species(c(s, list(measurement_types = types, source = source, path = dir)))
}

check_species <- function(s) {
  txt <- function(x) if (is.null(x) || !length(x) || is.na(x[1])) "" else trimws(as.character(x[1]))
  s$scientific_name <- txt(s$scientific_name)
  s$id <- txt(s$id)
  if (!nzchar(s$id)) s$id <- species_id(s$scientific_name)
  s$common_name <- txt(s$common_name)
  if (!nzchar(s$common_name)) s$common_name <- s$scientific_name
  on <- unlist(s$other_names %||% character())
  on <- trimws(as.character(on))
  s$other_names <- on[!is.na(on) & nzchar(on)]
  s$preparation <- txt(s$preparation)
  if (!s$preparation %in% species_preparations) s$preparation <- "section"
  s$axis_notes <- txt(s$axis_notes)
  s$notes <- txt(s$notes)
  s$examples <- check_examples(s$examples)
  s
}

# Example images: a data frame of `file` (relative to the species folder)
# and `caption`.
check_examples <- function(x) {
  empty <- data.frame(file = character(), caption = character(), stringsAsFactors = FALSE)
  if (is.null(x) || !length(x)) return(empty)
  if (!is.data.frame(x)) x <- do.call(rbind, lapply(x, as.data.frame, stringsAsFactors = FALSE))
  if (!"file" %in% names(x)) return(empty)
  out <- data.frame(file = as.character(x$file),
                    caption = as.character(x$caption %||% rep("", nrow(x))),
                    stringsAsFactors = FALSE)
  out$caption[is.na(out$caption)] <- ""
  out[!is.na(out$file) & nzchar(out$file), , drop = FALSE]
}

#' A species' example images
#'
#' Labelled images showing where to take the species' measurements. They
#' are listed in `species.json` and kept in the species folder; an edited
#' copy of a built-in species uses the built-in images if it has none of
#' its own.
#'
#' @param species A species from [read_species()].
#' @return A data frame with `path` (the image file) and `caption`; images
#'   that can't be found are left out.
#' @export
species_examples <- function(species) {
  ex <- check_examples(species$examples)
  builtin <- file.path(builtin_species_dir(), species$id)
  # A copy saved before the built-in species had example images lists none.
  if (!nrow(ex) && nzchar(species$id %||% "") && file.exists(file.path(builtin, "species.json"))) {
    ex <- check_examples(jsonlite::fromJSON(file.path(builtin, "species.json"))$examples)
  }
  dirs <- c(species$path, builtin)
  path <- vapply(ex$file, function(f) {
    hit <- file.path(dirs, f)
    hit <- hit[file.exists(hit)]
    if (length(hit)) hit[1] else NA_character_
  }, character(1), USE.NAMES = FALSE)
  out <- data.frame(path = path, caption = ex$caption, stringsAsFactors = FALSE)
  out[!is.na(out$path), , drop = FALSE]
}

species_dirs <- function(root) {
  if (is.null(root) || !nzchar(root) || !dir.exists(root)) return(character())
  d <- list.dirs(root, recursive = FALSE, full.names = TRUE)
  d[file.exists(file.path(d, "species.json"))]
}

#' The species library
#'
#' `species_library()` lists the built-in species and those in the shared
#' species folder. A shared species replaces a built-in one with the same ID.
#' `read_species()` reads one species, with its default measurement list.
#'
#' @param folder The shared species folder; see [species_folder()].
#' @param id A species ID, e.g. `"lates_calcarifer"`.
#' @return `species_library()`: a data frame with `id`, `common_name`,
#'   `scientific_name`, `other_names` (separated by `"; "`), `preparation`,
#'   `source` (`"built-in"` or `"shared"`) and `edited` (a shared copy of a
#'   built-in species), sorted by common name. `read_species()`: a list with
#'   those fields plus `axis_notes`, `notes`, `examples` (see
#'   [species_examples()]), `measurement_types` and `path`,
#'   or `NULL` if there is no such species.
#' @export
species_library <- function(folder = species_folder()) {
  builtin <- lapply(species_dirs(builtin_species_dir()), read_species_dir, source = "built-in")
  shared <- lapply(species_dirs(folder), read_species_dir, source = "shared")
  all <- Filter(Negate(is.null), c(builtin, shared))
  empty <- data.frame(id = character(), common_name = character(),
                      scientific_name = character(), other_names = character(),
                      preparation = character(), source = character(),
                      edited = logical(), stringsAsFactors = FALSE)
  if (!length(all)) return(empty)
  d <- do.call(rbind, lapply(all, function(s) {
    data.frame(id = s$id, common_name = s$common_name, scientific_name = s$scientific_name,
               other_names = paste(s$other_names, collapse = "; "),
               preparation = s$preparation, source = s$source, stringsAsFactors = FALSE)
  }))
  builtin_ids <- d$id[d$source == "built-in"]
  # Shared copies come last, so keep the last of each ID.
  d <- d[!duplicated(d$id, fromLast = TRUE), , drop = FALSE]
  d$edited <- d$source == "shared" & d$id %in% builtin_ids
  d <- d[order(tolower(d$common_name)), , drop = FALSE]
  rownames(d) <- NULL
  d
}

#' @rdname species_library
#' @export
read_species <- function(id, folder = species_folder()) {
  if (is.null(id) || length(id) != 1 || is.na(id) || !nzchar(id)) return(NULL)
  for (root in c(folder, builtin_species_dir())) {
    if (is.null(root) || !nzchar(root)) next
    d <- file.path(root, id)
    s <- read_species_dir(d, if (identical(root, folder)) "shared" else "built-in")
    if (!is.null(s)) return(s)
  }
  NULL
}

#' Save a species to the shared species folder
#'
#' Writes `<folder>/<id>/species.json` and `measurement_types.csv`. Saving a
#' built-in species makes an edited copy that replaces it on this computer
#' (and for everyone using the same shared folder).
#' `remove_shared_species()` deletes a species from the shared folder; a
#' built-in species of the same ID is used again.
#'
#' @param species A species list as returned by [read_species()] or
#'   [new_species()].
#' @param folder The shared species folder.
#' @param id A species ID.
#' @return `write_species()`: the species, read back.
#' @export
write_species <- function(species, folder = species_folder()) {
  if (is.null(folder)) {
    stop("Choose a shared species folder first.", call. = FALSE)
  }
  s <- check_species(species)
  if (!nzchar(s$id)) stop("A species needs a scientific name.", call. = FALSE)
  dir <- file.path(folder, s$id)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  json <- list(
    id = s$id, scientific_name = s$scientific_name, common_name = s$common_name,
    other_names = I(s$other_names), preparation = s$preparation,
    axis_notes = s$axis_notes, notes = s$notes, schema_version = SPECIES_SCHEMA_VERSION
  )
  if (nrow(s$examples)) json$examples <- s$examples
  f <- file.path(dir, "species.json")
  tmp <- paste0(f, ".tmp")
  writeLines(jsonlite::toJSON(json, auto_unbox = TRUE, pretty = TRUE), tmp)
  if (!file.rename(tmp, f)) stop("Could not write ", f, call. = FALSE)
  if (!is.null(s$measurement_types)) {
    ty <- check_measurement_types(s$measurement_types)
    f <- file.path(dir, "measurement_types.csv")
    tmp <- paste0(f, ".tmp")
    utils::write.csv(ty[, measurement_type_columns], tmp, row.names = FALSE, na = "")
    if (!file.rename(tmp, f)) stop("Could not write ", f, call. = FALSE)
  }
  # Bring the example images along when saving a copy elsewhere.
  for (f in s$examples$file) {
    to <- file.path(dir, f)
    from <- file.path(s$path %||% "", f)
    if (!file.exists(to) && file.exists(from)) {
      dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
      file.copy(from, to)
    }
  }
  read_species_dir(dir, "shared")
}

#' @rdname write_species
#' @export
remove_shared_species <- function(id, folder = species_folder()) {
  if (is.null(folder) || !nzchar(id)) return(invisible(FALSE))
  d <- file.path(folder, id)
  if (!file.exists(file.path(d, "species.json"))) return(invisible(FALSE))
  invisible(unlink(d, recursive = TRUE) == 0)
}

#' Start a new species
#'
#' @param scientific_name,common_name Names.
#' @param from A species to copy the preparation and measurement list from
#'   (not its notes), or `NULL` for the sectioned or whole starter list.
#' @param preparation `"section"` or `"whole"`, used when `from` is `NULL`.
#' @return A species list, not yet saved; see [write_species()].
#' @export
new_species <- function(scientific_name, common_name = "", from = NULL,
                        preparation = "section") {
  scientific_name <- trimws(scientific_name)
  if (!nzchar(scientific_name)) stop("Give the species' scientific name.", call. = FALSE)
  base <- if (!is.null(from)) from else list(
    preparation = preparation,
    measurement_types = starter_measurement_types(
      if (identical(preparation, "whole")) "whole" else "sectioned")
  )
  check_species(list(
    id = species_id(scientific_name), scientific_name = scientific_name,
    common_name = common_name, other_names = character(),
    preparation = base$preparation, axis_notes = "",
    notes = "", measurement_types = base$measurement_types
  ))
}

#' Guess a project's species from its fish metadata
#'
#' Looks in the `species`, `scientific_name`, `species_long`, `common_name`
#' and `common` columns for names in the species library (scientific,
#' common or other names, case ignored).
#'
#' @param metadata Fish metadata, e.g. from [read_metadata()].
#' @param library A species library from [species_library()].
#' @return The ID of the species most fish match, or `NA`.
#' @export
guess_species <- function(metadata, library = species_library()) {
  if (is.null(metadata) || !nrow(metadata) || !nrow(library)) return(NA_character_)
  cols <- intersect(c("species", "scientific_name", "species_long", "common_name", "common"),
                    names(metadata))
  if (!length(cols)) return(NA_character_)
  norm <- function(x) gsub("\\s+", " ", tolower(trimws(x)))
  names_of <- lapply(seq_len(nrow(library)), function(i) {
    norm(c(library$id[i], library$scientific_name[i], library$common_name[i],
           strsplit(library$other_names[i], "; ", fixed = TRUE)[[1]]))
  })
  vals <- norm(unlist(metadata[cols], use.names = FALSE))
  vals <- vals[!is.na(vals) & nzchar(vals)]
  n <- vapply(names_of, function(nm) sum(vals %in% nm), numeric(1))
  if (!any(n > 0)) return(NA_character_)
  library$id[which.max(n)]
}

#' Set a project's species
#'
#' Saved in the project's `protonibea.json`.
#'
#' @param project A project from [open_project()].
#' @param id A species ID, or `NA` to clear it.
#' @return The project, with `species` set.
#' @export
set_project_species <- function(project, id) {
  id <- if (is.null(id) || is.na(id) || !nzchar(id)) NA_character_ else id
  # A NULL value makes modifyList() drop the setting.
  update_project_config(project, species = if (is.na(id)) NULL else id)
  project$species <- id
  project
}

#' Do two measurement lists match?
#'
#' Compares the measurements, their kinds and units, and which are required
#' and the reference; order is ignored. Labels and descriptions are compared
#' too when `wording = TRUE`.
#'
#' @param a,b Measurement type data frames.
#' @param wording Also compare labels and descriptions.
#' @export
same_measurement_types <- function(a, b, wording = FALSE) {
  if (is.null(a) || is.null(b)) return(FALSE)
  key <- function(d) {
    d <- check_measurement_types(d)
    k <- paste(d$id, d$kind, d$unit, d$required, d$reference, sep = "|")
    if (wording) k <- paste(k, d$label, d$description %||% "", sep = "|")
    sort(k)
  }
  identical(key(a), key(b))
}
