#' Tables of many readings
#'
#' @param readings A list of readings, e.g. from [load_readings()].
#' @return Data frames: `readings_table()` one row per reading,
#'   `increments_table()` one row per mark, `transects_table()` one row per
#'   transect and `transect_points_table()` one row per transect vertex.
#'   Each has `image`, `fish_id` and `reader` columns.
#' @name readings_tables
NULL

ids_of <- function(r) {
  data.frame(image = r$image, fish_id = r$fish_id, otolith = r$otolith,
             preparation = r$preparation, reader = r$reader, read_type = r$read_type,
             read_number = r$read_number, stringsAsFactors = FALSE)
}

bind_per_reading <- function(readings, f, template) {
  rows <- lapply(readings, function(r) {
    d <- f(r)
    if (!nrow(d)) return(NULL)
    cbind(ids_of(r)[rep(1, nrow(d)), , drop = FALSE], d, row.names = NULL)
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) return(cbind(ids_of(new_reading("", ""))[0, ], template))
  do.call(rbind, rows)
}

#' @rdname readings_tables
#' @export
readings_table <- function(readings) {
  if (!length(readings)) return(reading_summary(new_reading("", ""))[0, ])
  out <- do.call(rbind, lapply(readings, reading_summary))
  out <- out[order(out$fish_id, out$image, out$reader, out$read_number), , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' @rdname readings_tables
#' @export
increments_table <- function(readings) {
  bind_per_reading(readings, increment_table, increment_table(new_reading("", "")))
}

#' @rdname readings_tables
#' @export
transects_table <- function(readings) {
  bind_per_reading(readings, transect_table, transect_table(new_reading("", "")))
}

#' @rdname readings_tables
#' @export
transect_points_table <- function(readings) {
  f <- function(r) {
    rows <- lapply(r$transects, function(t) {
      data.frame(transect = t$id, vertex = seq_len(nrow(t$points)), x = t$points$x,
                 y = t$points$y, distance_px = polyline_cumlength(t$points))
    })
    if (!length(rows)) return(data.frame(transect = character(), vertex = integer(),
                                         x = numeric(), y = numeric(), distance_px = numeric()))
    do.call(rbind, rows)
  }
  bind_per_reading(readings, f, f(new_reading("", "")))
}

#' Intensity profiles for many readings
#'
#' @param readings A list of readings.
#' @param project A project from [open_project()].
#' @inheritParams transect_profile
#' @return One row per sample, with `image`, `reader`, `transect`,
#'   `distance_px`, `distance_mm` and `intensity`.
#' @export
profiles_table <- function(readings, project, step = 1, width = 5) {
  readings <- Filter(function(r) length(r$transects) > 0, readings)
  rows <- list()
  for (img in unique(vapply(readings, `[[`, character(1), "image"))) {
    path <- file.path(project$images, img)
    if (!file.exists(path)) next
    m <- image_grey_matrix(path)
    for (r in Filter(function(r) r$image == img, readings)) {
      for (t in r$transects) {
        p <- transect_profile(m, t$points, step = step, width = width)
        if (!nrow(p)) next
        rows[[length(rows) + 1]] <- cbind(
          ids_of(r)[rep(1, nrow(p)), , drop = FALSE],
          data.frame(transect = t$id, distance_px = p$distance_px,
                     distance_mm = p$distance_px / px_per_mm(r), intensity = p$intensity),
          row.names = NULL
        )
      }
    }
  }
  if (!length(rows)) return(NULL)
  do.call(rbind, rows)
}

#' Export a project's data
#'
#' Writes tidy CSV tables, and optionally annotated images, to the project's
#' `exports` folder. Readings are joined to the fish metadata.
#'
#' @param project A project from [open_project()].
#' @param annotated_images Render an annotated image for every reading?
#' @param profiles Write intensity profiles (can be large)?
#' @param image_format `"jpg"` or `"png"` for annotated images.
#' @return Paths of the files written, invisibly.
#' @export
export_project <- function(project, annotated_images = TRUE, profiles = TRUE,
                           image_format = "jpg") {
  readings <- load_readings(project$readings)
  dir.create(project$exports, showWarnings = FALSE)
  md <- tryCatch(read_metadata(project), error = function(e) NULL)
  with_md <- function(d) {
    if (is.null(md) || !nrow(d)) return(d)
    extra <- md[, setdiff(names(md), intersect(names(md), setdiff(names(d), "fish_id"))), drop = FALSE]
    merge(d, extra, by = "fish_id", all.x = TRUE, sort = FALSE)
  }
  out <- character()
  write <- function(d, name) {
    f <- file.path(project$exports, name)
    utils::write.csv(d, f, row.names = FALSE, na = "")
    out <<- c(out, f)
  }
  write(with_md(readings_table(readings)), "readings.csv")
  write(with_md(increments_table(readings)), "increments.csv")
  write(transects_table(readings), "transects.csv")
  write(transect_points_table(readings), "transect_points.csv")
  if (profiles) {
    p <- profiles_table(readings, project)
    if (!is.null(p)) write(p, "profiles.csv")
  }
  if (annotated_images) {
    for (r in readings) {
      path <- file.path(project$images, r$image)
      if (!file.exists(path)) next
      fish <- if (!is.null(md)) md[md$fish_id %in% r$fish_id, , drop = FALSE] else NULL
      f <- annotated_image_path(project, r, image_format)
      render_annotated(r, path, f, fish = if (NROW(fish)) fish[1, ] else NULL)
      out <- c(out, f)
    }
  }
  invisible(out)
}

annotated_image_path <- function(project, r, format = "jpg") {
  file.path(project$exports, "annotated",
            sub("\\.json$", paste0(".", format),
                reading_filename(r$image, r$reader, r$read_type, r$read_number)))
}
