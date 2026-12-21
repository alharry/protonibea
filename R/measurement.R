# Measurements ------------------------------------------------------------------
#
# An image's measurement holds what is measured once per image, before any
# ageing: the scale bar, the core, the reference radius and other named
# morphometric lines, typed values such as otolith weight, and the otolith's
# condition. Readings of the image use its scale, core and reference radius.
# See DESIGN.md ("Measure tab").

MEASUREMENT_SCHEMA_VERSION <- 1L

measurement_kinds <- c("radius", "line", "path", "value")

measurement_type_columns <- c("id", "label", "kind", "unit", "required", "reference",
                              "description")

#' Otolith conditions that can be recorded for a measured image
#' @export
otolith_conditions <- c(
  "Chipped" = "chipped",
  "Broken" = "broken",
  "Section misses the core" = "off_core",
  "Crystalline (vaterite)" = "crystalline",
  "Poorly prepared" = "poor_preparation"
)

#' Starter lists of measurements
#'
#' Each project lists the measurements it takes in `measurement_types.csv`.
#' These starter lists are offered when a project has none. Every list has
#' exactly one `reference` radius: the axis that annulus distances are
#' standardised to for back-calculation.
#'
#' @param set `"sectioned"` or `"whole"`.
#' @return A data frame with columns `id`, `label`, `kind` (`radius`, `line`,
#'   `path` or `value`), `unit`, `required`, `reference` and `description`.
#' @export
starter_measurement_types <- function(set = c("sectioned", "whole")) {
  set <- match.arg(set)
  d <- switch(set,
    sectioned = data.frame(
      id = c("ventral_radius", "dorsal_radius", "section_height", "otolith_weight"),
      label = c("Ventral radius", "Dorsal radius", "Section height", "Otolith weight"),
      kind = c("radius", "radius", "line", "value"),
      unit = c("mm", "mm", "mm", "g"),
      required = c(TRUE, FALSE, FALSE, FALSE),
      reference = c(TRUE, FALSE, FALSE, FALSE),
      description = c(
        "Core to the ventral edge along the ageing axis, beside the sulcus.",
        "Core to the dorsal edge.",
        "Dorsal to ventral edge, through the core.",
        "Weight of one undamaged otolith (g, 3 decimals)."
      )
    ),
    whole = data.frame(
      id = c("posterior_radius", "otolith_length", "otolith_width", "otolith_weight"),
      label = c("Posterior radius", "Otolith length", "Otolith width", "Otolith weight"),
      kind = c("radius", "line", "line", "value"),
      unit = c("mm", "mm", "mm", "g"),
      required = c(TRUE, FALSE, FALSE, FALSE),
      reference = c(TRUE, FALSE, FALSE, FALSE),
      description = c(
        "Core to the posterior edge along the reading axis.",
        "Tip of the rostrum to the posterior edge.",
        "Dorsal to ventral edge at the widest point, at right angles to the length.",
        "Weight of one undamaged otolith (g, 3 decimals)."
      )
    )
  )
  d$stringsAsFactors <- NULL
  d
}

#' Catalogue of common otolith measurements
#'
#' The measurements offered when choosing a project's list on the Measure
#' tab, grouped by preparation. A project is one species, so its list
#' applies to every otolith in it; names of your own can be added too.
#'
#' @return A data frame with `id`, `label`, `kind`, `unit`, `preparation`
#'   (`section`, `whole` or `any`) and `description`.
#' @export
measurement_catalogue <- function() {
  row <- function(id, label, kind, unit, preparation, description) {
    data.frame(id = id, label = label, kind = kind, unit = unit, preparation = preparation,
               description = description, stringsAsFactors = FALSE)
  }
  rbind(
    row("ventral_radius", "Ventral radius", "radius", "mm", "section",
        "Core to the ventral edge along the ageing axis, beside the sulcus."),
    row("dorsal_radius", "Dorsal radius", "radius", "mm", "section",
        "Core to the dorsal edge."),
    row("sulcus_radius", "Sulcus radius", "radius", "mm", "section",
        "Core to the edge along the sulcus acusticus."),
    row("proximal_radius", "Proximal radius", "radius", "mm", "section",
        "Core to the proximal (inner, sulcus side) face."),
    row("distal_radius", "Distal radius", "radius", "mm", "section",
        "Core to the distal (outer) face."),
    row("section_height", "Section height", "line", "mm", "section",
        "Dorsal to ventral edge, through the core."),
    row("section_width", "Section width", "line", "mm", "section",
        "Proximal to distal face, through the core (section thickness of the otolith)."),
    row("posterior_radius", "Posterior radius", "radius", "mm", "whole",
        "Core to the posterior edge along the reading axis."),
    row("posterodorsal_radius", "Posterodorsal radius", "radius", "mm", "whole",
        "Core to the posterodorsal tip, along the long posterior axis (proximal surface)."),
    row("anterior_radius", "Anterior radius", "radius", "mm", "whole",
        "Core to the tip of the rostrum."),
    row("otolith_length", "Otolith length", "line", "mm", "whole",
        "Tip of the rostrum to the posterior edge."),
    row("otolith_width", "Otolith width", "line", "mm", "whole",
        "Dorsal to ventral edge at the widest point, at right angles to the length."),
    row("antirostrum_length", "Antirostrum length", "line", "mm", "whole",
        "Notch (excisura) to the tip of the antirostrum."),
    row("otolith_weight", "Otolith weight", "value", "g", "any",
        "Weight of one undamaged otolith (g, 3 decimals)."),
    row("otolith_thickness", "Otolith thickness", "value", "mm", "any",
        "Thickness of the whole otolith (e.g. with callipers).")
  )
}

#' Build a project's measurement list from chosen measurements
#'
#' @param pool Candidate measurements: a data frame like
#'   [measurement_catalogue()], plus any of your own.
#' @param ids IDs of the measurements to keep, in any order (the result
#'   keeps the order of `pool`).
#' @param reference ID of the reference radius; must be one of `ids` and a
#'   radius.
#' @param required IDs of measurements that must be taken before an image
#'   counts as measured (the reference radius always is).
#' @return A checked measurement types data frame.
#' @export
choose_measurement_types <- function(pool, ids, reference, required = character()) {
  ids <- unique(as.character(ids))
  if (!length(ids)) stop("Choose at least one measurement.", call. = FALSE)
  if (length(reference) != 1 || is.na(reference) || !nzchar(reference) ||
      !reference %in% ids) {
    stop("Choose a reference radius (one of the chosen radii).", call. = FALSE)
  }
  d <- pool[pool$id %in% ids, , drop = FALSE]
  if (d$kind[d$id == reference] != "radius") {
    stop("The reference must be a radius (core to edge).", call. = FALSE)
  }
  d$reference <- d$id == reference
  d$required <- d$id %in% required | d$reference
  if (is.null(d$description)) d$description <- ""
  check_measurement_types(d[, measurement_type_columns])
}

measurement_types_path <- function(project) file.path(project$root, "measurement_types.csv")

#' Read and write a project's list of measurements
#'
#' `read_measurement_types()` returns `NULL` if the project has no list yet.
#'
#' @param project A project from [open_project()].
#' @param types A data frame as returned by [starter_measurement_types()].
#' @export
read_measurement_types <- function(project) {
  path <- measurement_types_path(project)
  if (!file.exists(path)) return(NULL)
  d <- read_csv_chr(path)
  check_measurement_types(d)
}

#' @rdname read_measurement_types
#' @export
write_measurement_types <- function(project, types) {
  types <- check_measurement_types(types)
  path <- measurement_types_path(project)
  tmp <- paste0(path, ".tmp")
  utils::write.csv(types[, measurement_type_columns], tmp, row.names = FALSE, na = "")
  if (!file.rename(tmp, path)) stop("Could not write ", path, call. = FALSE)
  invisible(types)
}

as_flag <- function(x) toupper(trimws(as.character(x))) %in% c("TRUE", "T", "YES", "Y", "1")

check_measurement_types <- function(d) {
  for (col in setdiff(measurement_type_columns, names(d))) {
    d[[col]] <- if (col %in% c("required", "reference")) FALSE else ""
  }
  d <- d[!is.na(d$id) & nzchar(trimws(d$id)), , drop = FALSE]
  d$id <- trimws(d$id)
  d$label <- ifelse(is.na(d$label) | !nzchar(d$label), d$id, d$label)
  d$kind <- tolower(trimws(d$kind))
  bad <- !d$kind %in% measurement_kinds
  if (any(bad)) {
    stop("Unknown measurement kind for ", paste(d$id[bad], collapse = ", "),
         ": use ", paste(measurement_kinds, collapse = ", "), ".", call. = FALSE)
  }
  if (anyDuplicated(d$id)) {
    stop("Measurement IDs must be unique: ", paste(unique(d$id[duplicated(d$id)]),
                                                   collapse = ", "), call. = FALSE)
  }
  d$unit <- ifelse(is.na(d$unit) | !nzchar(d$unit),
                   ifelse(d$kind == "value", "", "mm"), d$unit)
  d$required <- as_flag(d$required)
  d$reference <- as_flag(d$reference) & d$kind == "radius"
  if (sum(d$reference) > 1) {
    stop("Only one measurement can be the reference radius.", call. = FALSE)
  }
  d$description <- ifelse(is.na(d$description), "", d$description)
  rownames(d) <- NULL
  d[, measurement_type_columns]
}

#' Make a measurement ID from a label
#' @param label A label such as `"Sulcus length"`.
#' @param taken IDs already in use.
#' @export
measurement_id <- function(label, taken = character()) {
  id <- gsub("^_+|_+$", "", gsub("[^a-z0-9]+", "_", tolower(label)))
  if (!nzchar(id)) id <- "measurement"
  base <- id
  k <- 1
  while (id %in% taken) {
    k <- k + 1
    id <- paste0(base, "_", k)
  }
  id
}

reference_type <- function(types) {
  if (is.null(types)) return(NULL)
  r <- types[types$reference, , drop = FALSE]
  if (nrow(r)) as.list(r[1, ]) else NULL
}

# The measurement object --------------------------------------------------------

#' Create an empty measurement for an image
#'
#' @param image Image path relative to the project's `images` folder.
#' @param fish_id,otolith,preparation From the image link.
#' @param scale_mm Default length of the scale bar in mm.
#' @return A measurement (a list).
#' @export
new_measurement <- function(image, fish_id = NA_character_, otolith = NA_character_,
                            preparation = NA_character_, scale_mm = 1) {
  list(
    schema_version = MEASUREMENT_SCHEMA_VERSION,
    image = image,
    fish_id = fish_id,
    otolith = otolith,
    preparation = preparation,
    scale = list(points = empty_points(), length_mm = as.numeric(scale_mm),
                 px_per_mm = NA_real_),
    core = empty_points(),
    lines = list(),
    values = list(),
    condition = character(),
    comments = "",
    measured_by = NA_character_,
    computer_user = computer_user(),
    created = NA_character_,
    modified = NA_character_
  )
}

#' Edit a measurement
#'
#' Functions that return a modified copy of a measurement. The scale bar is
#' edited with [add_scale_point()] and [set_scale_length()], as for readings.
#'
#' * `measure_core()` places the core; radius lines start at the core and
#'   move with it.
#' * `measure_point()` adds a click to a measurement: for a `radius` it sets
#'   the edge (the line runs from the core); for a `line` the first click is
#'   one end and the second the other (a third starts again); for a `path`
#'   it adds a vertex.
#' * `set_measurement_value()` sets a typed value (`NA` clears it).
#' * `remove_measurement()` deletes a line.
#' * `remove_nearest_measured()` removes the nearest scale point, core or
#'   line vertex.
#'
#' @param m A measurement.
#' @param x,y Coordinates in image pixels.
#' @param id Measurement ID.
#' @param kind Measurement kind (`radius`, `line` or `path`).
#' @param value A number.
#' @param tol Largest distance at which something is removed.
#' @return The modified measurement.
#' @name edit_measurement
NULL

#' @rdname edit_measurement
#' @export
measure_core <- function(m, x, y) {
  m$core <- point(x, y)
  for (id in names(m$lines)) {
    if (identical(m$lines[[id]]$kind, "radius")) m$lines[[id]]$points[1, ] <- point(x, y)
  }
  m
}

#' @rdname edit_measurement
#' @export
measure_point <- function(m, id, kind, x, y) {
  kind <- match.arg(kind, c("radius", "line", "path"))
  old <- m$lines[[id]]$points %||% empty_points()
  pts <- switch(kind,
    radius = {
      if (!nrow(m$core)) stop("Place the core first: radii start at the core.", call. = FALSE)
      rbind(m$core, point(x, y))
    },
    line = if (nrow(old) == 1) rbind(old, point(x, y)) else point(x, y),
    path = rbind(old, point(x, y))
  )
  m$lines[[id]] <- list(kind = kind, points = pts)
  m
}

#' @rdname edit_measurement
#' @export
set_measurement_value <- function(m, id, value) {
  v <- suppressWarnings(as.numeric(value))
  if (!length(v) || is.na(v)) m$values[[id]] <- NULL else m$values[[id]] <- v
  if (!length(m$values)) m$values <- list()
  m
}

#' @rdname edit_measurement
#' @export
remove_measurement <- function(m, id) {
  m$lines[[id]] <- NULL
  if (!length(m$lines)) m$lines <- list()
  m
}

#' @rdname edit_measurement
#' @export
clear_measurement <- function(m) {
  m$scale$points <- m$scale$points[0, , drop = FALSE]
  m <- update_calibration(m)
  m$core <- m$core[0, , drop = FALSE]
  m$lines <- list()
  m$values <- list()
  m
}

#' @rdname edit_measurement
#' @export
remove_nearest_measured <- function(m, x, y, tol = Inf) {
  best <- list(d = Inf)
  consider <- function(kind, px, py, ...) {
    if (!length(px)) return()
    d <- sqrt((px - x)^2 + (py - y)^2)
    i <- which.min(d)
    if (d[i] < best$d) best <<- list(kind = kind, d = d[i], i = i, ...)
  }
  for (id in names(m$lines)) {
    p <- m$lines[[id]]$points
    d_x <- p$x
    if (identical(m$lines[[id]]$kind, "radius") && nrow(p)) d_x[1] <- Inf # the core
    consider("line", d_x, p$y, id = id)
  }
  consider("core", m$core$x, m$core$y)
  consider("scale", m$scale$points$x, m$scale$points$y)
  if (!is.finite(best$d) || best$d > tol) return(m)
  switch(best$kind,
    line = {
      ln <- m$lines[[best$id]]
      p <- ln$points[-best$i, , drop = FALSE]
      rownames(p) <- NULL
      if (nrow(p) < 2 && ln$kind != "line") m <- remove_measurement(m, best$id)
      else if (!nrow(p)) m <- remove_measurement(m, best$id)
      else m$lines[[best$id]]$points <- p
    },
    core = {
      m$core <- empty_points()
    },
    scale = {
      m$scale$points <- m$scale$points[-best$i, , drop = FALSE]
      m <- update_calibration(m)
    }
  )
  m
}

#' Values of an image's measurements
#'
#' One row per measurement type: its length (for lines) or typed value, in
#' the type's unit. Line lengths are `NA` until the image is calibrated.
#'
#' @param m A measurement (or `NULL`).
#' @param types The project's measurement types.
#' @return A data frame with `id`, `label`, `kind`, `unit`, `required`,
#'   `reference`, `value`, `value_px` and `done`.
#' @export
measurement_table <- function(m, types) {
  if (is.null(types) || !nrow(types)) {
    return(data.frame(id = character(), label = character(), kind = character(),
                      unit = character(), required = logical(), reference = logical(),
                      value = numeric(), value_px = numeric(), done = logical()))
  }
  ppm <- if (is.null(m)) NA_real_ else px_per_mm(m)
  px <- vapply(seq_len(nrow(types)), function(i) {
    if (is.null(m) || types$kind[i] == "value") return(NA_real_)
    p <- m$lines[[types$id[i]]]$points
    if (is.null(p) || nrow(p) < 2) NA_real_ else polyline_length(p)
  }, numeric(1))
  val <- vapply(seq_len(nrow(types)), function(i) {
    if (types$kind[i] == "value") return(as.numeric(m$values[[types$id[i]]] %||% NA_real_))
    px[i] / ppm
  }, numeric(1))
  data.frame(types[, c("id", "label", "kind", "unit", "required", "reference")],
             value = val, value_px = px, done = !is.na(val), stringsAsFactors = FALSE)
}

polyline_length <- function(p) {
  if (nrow(p) < 2) return(0)
  sum(sqrt(diff(p$x)^2 + diff(p$y)^2))
}

#' Is an image ready to be annotated?
#'
#' An image can be annotated once it is calibrated, its core is placed and
#' its reference radius measured. `measurement_problems()` says what is
#' missing (an empty vector when ready); `measurement_complete()` also
#' requires every measurement marked `required`.
#'
#' @param m A measurement (or `NULL`).
#' @param types The project's measurement types.
#' @export
measurement_problems <- function(m, types) {
  ref <- reference_type(types)
  if (is.null(ref)) return("Choose which measurement is the reference radius (Measure tab).")
  if (is.null(m)) return("not measured yet")
  c(
    if (is.na(px_per_mm(m))) "scale bar",
    if (!nrow(m$core)) "core",
    if (is.null(m$lines[[ref$id]]) || nrow(m$lines[[ref$id]]$points) < 2) tolower(ref$label)
  )
}

#' @rdname measurement_problems
#' @export
measurement_ready <- function(m, types) length(measurement_problems(m, types)) == 0

#' @rdname measurement_problems
#' @export
measurement_complete <- function(m, types) {
  if (!measurement_ready(m, types)) return(FALSE)
  tb <- measurement_table(m, types)
  all(tb$done[tb$required])
}

has_measurement_content <- function(m) {
  nrow(m$scale$points) > 0 || nrow(m$core) > 0 || length(m$lines) > 0 ||
    length(m$values) > 0 || length(m$condition) > 0 || nzchar(m$comments)
}

# Persistence -----------------------------------------------------------------------

measurement_filename <- function(image) paste0(sanitize_name(image), ".json")

#' Save and load measurements
#'
#' One JSON file per image in the project's `measurements` folder.
#'
#' @param m A measurement.
#' @param dir A `measurements` folder (e.g. `project$measurements`).
#' @param image Image path relative to the `images` folder.
#' @param path Path to a measurement JSON file.
#' @return `save_measurement()` returns the saved measurement invisibly;
#'   `load_measurement()` a measurement or `NULL`; `load_measurements()` a
#'   list of measurements named by image.
#' @name measurement_io
NULL

#' @rdname measurement_io
#' @export
save_measurement <- function(m, dir) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  now <- now_iso()
  if (is.na(m$created %||% NA)) m$created <- now
  m$modified <- now
  out <- m
  out$lines <- lapply(m$lines, function(l) list(kind = l$kind, points = l$points))
  if (!length(out$lines)) out$lines <- structure(list(), names = character())
  if (!length(out$values)) out$values <- structure(list(), names = character())
  out$app_version <- as.character(utils::packageVersion("protonibea"))
  json <- jsonlite::toJSON(out, auto_unbox = TRUE, pretty = TRUE, dataframe = "rows",
                           na = "null", null = "null", digits = NA)
  path <- file.path(dir, measurement_filename(m$image))
  tmp <- paste0(path, ".tmp")
  writeLines(json, tmp, useBytes = TRUE)
  if (!file.rename(tmp, path)) {
    file.copy(tmp, path, overwrite = TRUE)
    unlink(tmp)
  }
  invisible(m)
}

#' @rdname measurement_io
#' @export
read_measurement_file <- function(path) {
  x <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  v <- as.integer(x$schema_version %||% 1L)
  if (v > MEASUREMENT_SCHEMA_VERSION) {
    stop("Measurement was saved by a newer version of protonibea. Please update the package.",
         call. = FALSE)
  }
  as_measurement(x)
}

#' @rdname measurement_io
#' @export
load_measurement <- function(dir, image) {
  path <- file.path(dir, measurement_filename(image))
  if (!file.exists(path)) return(NULL)
  read_measurement_file(path)
}

#' @rdname measurement_io
#' @export
load_measurements <- function(dir) {
  if (is.null(dir) || !dir.exists(dir)) return(list())
  files <- list.files(dir, pattern = "\\.json$", full.names = TRUE)
  out <- lapply(files, function(f) {
    tryCatch(read_measurement_file(f), error = function(e) {
      warning("Could not read ", basename(f), ": ", conditionMessage(e), call. = FALSE)
      NULL
    })
  })
  out <- Filter(Negate(is.null), out)
  stats::setNames(out, vapply(out, `[[`, "", "image"))
}

as_measurement <- function(x) {
  m <- new_measurement(
    image = scalar(x$image, NA_character_, as.character),
    fish_id = scalar(x$fish_id, NA_character_, as.character),
    otolith = scalar(x$otolith, NA_character_, as.character),
    preparation = scalar(x$preparation, NA_character_, as.character)
  )
  m$scale$points <- pts_from_json(x$scale$points)
  m$scale$length_mm <- scalar(x$scale$length_mm, 1, as.numeric)
  m <- update_calibration(m)
  m$core <- pts_from_json(x$core)
  for (id in names(x$lines %||% list())) {
    l <- x$lines[[id]]
    m$lines[[id]] <- list(kind = scalar(l$kind, "line", as.character),
                          points = pts_from_json(l$points))
  }
  for (id in names(x$values %||% list())) {
    v <- scalar(x$values[[id]], NA_real_, as.numeric)
    if (!is.na(v)) m$values[[id]] <- v
  }
  m$condition <- as.character(unlist(x$condition %||% list()))
  m$comments <- scalar(x$comments, "", as.character)
  m$measured_by <- scalar(x$measured_by, NA_character_, as.character)
  m$computer_user <- scalar(x$computer_user, NA_character_, as.character)
  m$created <- scalar(x$created, NA_character_, as.character)
  m$modified <- scalar(x$modified, NA_character_, as.character)
  m
}

#' Table of all measurements in a project
#'
#' One row per measured image, with one column per measurement type (named
#' `<id>_<unit>`), the scale, and the otolith's condition.
#'
#' @param measurements A list of measurements (from [load_measurements()]).
#' @param types The project's measurement types.
#' @return A data frame.
#' @export
measurements_table <- function(measurements, types) {
  if (!length(measurements)) return(data.frame(image = character()))
  rows <- lapply(measurements, function(m) {
    tb <- measurement_table(m, types)
    vals <- stats::setNames(as.list(tb$value),
                            paste0(tb$id, ifelse(nzchar(tb$unit), paste0("_", tb$unit), "")))
    data.frame(
      image = m$image, fish_id = m$fish_id %||% NA_character_,
      otolith = m$otolith %||% NA_character_, preparation = m$preparation %||% NA_character_,
      vals,
      px_per_mm = px_per_mm(m),
      ready = measurement_ready(m, types),
      condition = paste(m$condition, collapse = ";"),
      comments = m$comments %||% "",
      measured_by = m$measured_by %||% NA_character_,
      modified = m$modified %||% NA_character_,
      check.names = FALSE, stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

# Readings use the image's measurement ------------------------------------------

#' Bring a reading into line with its image's measurement
#'
#' The reading takes the measurement's scale and core (its transects move to
#' start at the core) and gets the reference radius as a fixed transect `R`,
#' which becomes the primary transect if there is none. Marks are re-snapped
#' to transects that moved.
#'
#' @param r A reading.
#' @param m The image's measurement.
#' @param types The project's measurement types.
#' @return The updated reading.
#' @export
apply_measurement <- function(r, m, types) {
  if (is.null(m)) return(r)
  r$scale <- m$scale
  if (nrow(m$core) && (!nrow(r$core) || !isTRUE(all.equal(r$core, m$core)))) {
    r <- set_core(r, m$core$x, m$core$y)
  }
  ref <- reference_type(types)
  pts <- if (!is.null(ref)) m$lines[[ref$id]]$points else NULL
  if (!is.null(pts) && nrow(pts) >= 2) {
    old <- r$transects$R
    if (is.null(old) || !isTRUE(all.equal(old$points, pts)) || !identical(old$label, ref$label)) {
      r$transects$R <- list(id = "R", label = ref$label, points = pts, fixed = TRUE)
      # Keep R first, so it is listed (and drawn) before the reader's transects.
      r$transects <- r$transects[c("R", setdiff(names(r$transects), "R"))]
      r <- resnap_marks(r, "R")
    }
    if (is.na(r$primary_transect)) r$primary_transect <- "R"
  }
  r
}

#' Update the saved readings of an image after its measurement changes
#'
#' @param project A project from [open_project()].
#' @param m The image's measurement.
#' @param types The project's measurement types.
#' @return The number of readings updated, invisibly.
#' @export
update_reading_measurements <- function(project, m, types) {
  n <- 0L
  prefix <- paste0(sanitize_name(m$image), "__")
  files <- list.files(project$readings, pattern = "\\.json$", full.names = TRUE)
  for (f in files[startsWith(basename(files), prefix)]) {
    r <- tryCatch(read_reading_file(f), error = function(e) NULL)
    if (is.null(r) || !identical(r$image, m$image)) next
    new <- apply_measurement(r, m, types)
    if (!identical(new, r)) {
      save_reading(new, project$readings)
      n <- n + 1L
    }
  }
  invisible(n)
}

# Re-read only the measurement files that are new or changed since `current`
# was loaded (by file modification time), and drop those deleted. Keeps tab
# switches quick in large shared projects.
refresh_measurements <- function(dir, current = list()) {
  files <- if (dir.exists(dir)) list.files(dir, pattern = "\\.json$", full.names = TRUE) else character()
  mt <- file.mtime(files)
  names(mt) <- basename(files)
  old <- attr(current, "mtimes") %||% stats::setNames(as.POSIXct(character()), character())
  changed <- names(mt)[is.na(old[names(mt)]) | mt != old[names(mt)]]
  out <- current
  attr(out, "mtimes") <- NULL
  # Drop measurements whose file has gone.
  keep <- measurement_filename(names(out)) %in% names(mt)
  out <- out[keep]
  for (f in changed) {
    m <- tryCatch(read_measurement_file(file.path(dir, f)), error = function(e) NULL)
    if (!is.null(m)) out[[m$image]] <- m
  }
  attr(out, "mtimes") <- mt
  out
}
