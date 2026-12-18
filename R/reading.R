# Reading data model ------------------------------------------------------------
#
# A reading is one reader's interpretation of one image. See DESIGN.md for
# the fields. All coordinates are image pixels with the origin top-left.

SCHEMA_VERSION <- 1L

mark_types <- c("annulus", "check")

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x

empty_points <- function() data.frame(x = numeric(), y = numeric())

point <- function(x, y) data.frame(x = as.numeric(x), y = as.numeric(y))

empty_marks <- function() {
  data.frame(transect = character(), type = character(), distance_px = numeric(),
             x = numeric(), y = numeric(), stringsAsFactors = FALSE)
}

now_iso <- function() format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")

#' Create an empty reading
#'
#' @param image Image path relative to the project's `images` folder.
#' @param reader Reader ID.
#' @param fish_id,otolith,preparation From the image link.
#' @param read_type Kind of read; `"standard"` in this version.
#' @param read_number Read number for this reader, image and type.
#' @param scale_mm Default length of the scale bar in mm.
#' @return A reading (a list).
#' @export
new_reading <- function(image, reader, fish_id = NA_character_, otolith = NA_character_,
                        preparation = NA_character_, read_type = "standard",
                        read_number = 1L, scale_mm = 1) {
  list(
    schema_version = SCHEMA_VERSION,
    image = image,
    fish_id = fish_id,
    otolith = otolith,
    preparation = preparation,
    reader = reader,
    computer_user = computer_user(),
    read_type = read_type,
    read_number = as.integer(read_number),
    scale = list(points = empty_points(), length_mm = as.numeric(scale_mm),
                 px_per_mm = NA_real_),
    core = empty_points(),
    transects = list(),
    primary_transect = NA_character_,
    marks = empty_marks(),
    age_override = FALSE,
    age = NA_integer_,
    edge_type = NA_character_,
    readability = NA_integer_,
    comments = "",
    created = NA_character_,
    modified = NA_character_
  )
}

# Editing -----------------------------------------------------------------------

#' Edit a reading
#'
#' Functions that return a modified copy of a reading.
#'
#' * `add_scale_point()` adds an end of the scale bar; a third click starts a
#'   new bar.
#' * `set_core()` places the core; every transect starts at the core and
#'   moves with it.
#' * `new_transect()` starts a transect at the core; `add_transect_point()`
#'   extends one. The last vertex of a transect is the otolith edge.
#' * `add_mark()` snaps a mark to the nearest transect;
#'   `add_mark_at_distance()` places one at a distance along a transect.
#' * `remove_nearest()` removes the nearest scale point, core, transect
#'   vertex or mark.
#'
#' @param r A reading.
#' @param x,y Coordinates in image pixels.
#' @param mm Real length of the scale bar in mm.
#' @param id Transect ID, e.g. `"T1"`.
#' @param label Optional transect label, e.g. `"ventral"`.
#' @param type Mark type: `"annulus"` or `"check"`.
#' @param transect Transect ID; `NULL` means the nearest transect.
#' @param max_offset Largest distance from a transect at which a mark is
#'   accepted.
#' @param distance Distance along the transect in pixels.
#' @param tol Largest distance at which `remove_nearest()` removes something.
#' @param keep For `remove_nearest()`: things never removed (`"core"`,
#'   `"scale"`), e.g. because they come from the image's measurement.
#'   Fixed transects (the reference radius) are never removed.
#' @param keep_measured For `clear_marks()`: keep the core and the fixed
#'   reference transect.
#' @return The modified reading.
#' @name edit_reading
NULL

#' @rdname edit_reading
#' @export
add_scale_point <- function(r, x, y) {
  sp <- r$scale$points
  r$scale$points <- if (nrow(sp) >= 2) point(x, y) else rbind(sp, point(x, y))
  update_calibration(r)
}

#' @rdname edit_reading
#' @export
set_scale_length <- function(r, mm) {
  r$scale$length_mm <- suppressWarnings(as.numeric(mm))
  update_calibration(r)
}

update_calibration <- function(r) {
  sp <- r$scale$points
  mm <- r$scale$length_mm
  r$scale$px_per_mm <- NA_real_
  if (nrow(sp) == 2 && length(mm) == 1 && is.finite(mm) && mm > 0) {
    d <- sqrt(diff(sp$x)^2 + diff(sp$y)^2)
    if (d > 0) r$scale$px_per_mm <- d / mm
  }
  r
}

#' Pixels per mm for a reading, or NA if it is not calibrated
#' @param r A reading.
#' @export
px_per_mm <- function(r) {
  v <- r$scale$px_per_mm
  if (length(v) == 1 && is.finite(v) && v > 0) v else NA_real_
}

#' @rdname edit_reading
#' @export
set_core <- function(r, x, y) {
  r$core <- point(x, y)
  for (id in names(r$transects)) {
    r$transects[[id]]$points[1, ] <- point(x, y)
    r <- resnap_marks(r, id)
  }
  r
}

transect_ids <- function(r) names(r$transects) %||% character()

#' @rdname edit_reading
#' @export
new_transect <- function(r, label = "") {
  if (nrow(r$core) == 0) stop("Place the core before drawing a transect.", call. = FALSE)
  ids <- transect_ids(r)
  n <- suppressWarnings(as.integer(sub("^T", "", ids)))
  id <- paste0("T", max(c(0L, n), na.rm = TRUE) + 1L)
  r$transects[[id]] <- list(id = id, label = label, points = r$core, fixed = FALSE)
  if (is.na(r$primary_transect)) r$primary_transect <- id
  r
}

#' @rdname edit_reading
#' @export
add_transect_point <- function(r, id, x, y) {
  if (!id %in% transect_ids(r)) stop("No transect '", id, "'.", call. = FALSE)
  r$transects[[id]]$points <- rbind(r$transects[[id]]$points, point(x, y))
  resnap_marks(r, id)
}

#' @rdname edit_reading
#' @export
remove_transect <- function(r, id) {
  if (isTRUE(r$transects[[id]]$fixed)) {
    stop("Transect ", id, " is the reference radius; change it on the Measure tab.",
         call. = FALSE)
  }
  r$transects[[id]] <- NULL
  if (length(r$transects) == 0) r$transects <- list()
  r$marks <- r$marks[r$marks$transect != id, , drop = FALSE]
  if (identical(r$primary_transect, id)) {
    r$primary_transect <- if (length(r$transects)) names(r$transects)[1] else NA_character_
  }
  r
}

#' @rdname edit_reading
#' @export
set_primary_transect <- function(r, id) {
  if (!id %in% transect_ids(r)) stop("No transect '", id, "'.", call. = FALSE)
  r$primary_transect <- id
  r
}

#' @rdname edit_reading
#' @export
set_transect_label <- function(r, id, label) {
  r$transects[[id]]$label <- label
  r
}

# Re-project a transect's marks after its vertices change.
resnap_marks <- function(r, id) {
  i <- which(r$marks$transect == id)
  if (!length(i)) return(r)
  p <- r$transects[[id]]$points
  for (k in i) {
    pr <- project_to_polyline(p, r$marks$x[k], r$marks$y[k])
    r$marks$distance_px[k] <- pr$distance
    r$marks$x[k] <- pr$x
    r$marks$y[k] <- pr$y
  }
  r
}

usable_transects <- function(r) {
  Filter(function(t) nrow(t$points) >= 2, r$transects)
}

#' @rdname edit_reading
#' @export
add_mark <- function(r, x, y, type = "annulus", transect = NULL, max_offset = Inf) {
  type <- match.arg(type, mark_types)
  ts <- usable_transects(r)
  if (!is.null(transect)) ts <- ts[intersect(transect, names(ts))]
  if (!length(ts)) return(r)
  proj <- lapply(ts, function(t) project_to_polyline(t$points, x, y))
  best <- which.min(vapply(proj, `[[`, numeric(1), "offset"))
  pr <- proj[[best]]
  if (pr$offset > max_offset) return(r)
  r$marks <- rbind(r$marks, data.frame(
    transect = names(ts)[best], type = type, distance_px = pr$distance,
    x = pr$x, y = pr$y, stringsAsFactors = FALSE
  ))
  r
}

#' @rdname edit_reading
#' @export
add_mark_at_distance <- function(r, transect, distance, type = "annulus") {
  type <- match.arg(type, mark_types)
  t <- r$transects[[transect]]
  if (is.null(t) || nrow(t$points) < 2) return(r)
  p <- polyline_points_at(t$points, distance)
  r$marks <- rbind(r$marks, data.frame(
    transect = transect, type = type, distance_px = p$distance,
    x = p$x, y = p$y, stringsAsFactors = FALSE
  ))
  r
}

#' @rdname edit_reading
#' @export
remove_nearest <- function(r, x, y, tol = Inf, keep = character()) {
  cand <- list()
  dist <- function(px, py) sqrt((px - x)^2 + (py - y)^2)
  add <- function(kind, d, ...) {
    if (length(d)) {
      i <- which.min(d)
      cand[[length(cand) + 1]] <<- list(kind = kind, d = d[i], i = i, ...)
    }
  }
  # Marks first: they sit on transect lines and should win ties.
  add("mark", dist(r$marks$x, r$marks$y))
  for (id in transect_ids(r)) {
    p <- r$transects[[id]]$points
    if (nrow(p) >= 2 && !isTRUE(r$transects[[id]]$fixed)) {
      d <- dist(p$x, p$y)
      d[1] <- Inf # the first vertex is the core
      add("vertex", d, id = id)
    }
  }
  if (!"core" %in% keep) add("core", dist(r$core$x, r$core$y))
  if (!"scale" %in% keep) add("scale", dist(r$scale$points$x, r$scale$points$y))
  if (!length(cand)) return(r)
  best <- cand[[which.min(vapply(cand, `[[`, numeric(1), "d"))]]
  if (!is.finite(best$d) || best$d > tol) return(r)

  switch(best$kind,
    mark = {
      r$marks <- r$marks[-best$i, , drop = FALSE]
    },
    vertex = {
      p <- r$transects[[best$id]]$points[-best$i, , drop = FALSE]
      rownames(p) <- NULL
      if (nrow(p) < 2) {
        r <- remove_transect(r, best$id)
      } else {
        r$transects[[best$id]]$points <- p
        r <- resnap_marks(r, best$id)
      }
    },
    core = {
      r$core <- empty_points()
    },
    scale = {
      r$scale$points <- r$scale$points[-best$i, , drop = FALSE]
      r <- update_calibration(r)
    }
  )
  rownames(r$marks) <- NULL
  r
}

#' @rdname edit_reading
#' @export
clear_marks <- function(r, keep_measured = FALSE) {
  if (keep_measured) {
    # Keep what comes from the image's measurement: core and fixed transects.
    fixed <- Filter(function(t) isTRUE(t$fixed), r$transects)
    r$transects <- if (length(fixed)) fixed else list()
    r$primary_transect <- if (length(fixed)) names(fixed)[1] else NA_character_
  } else {
    r$core <- empty_points()
    r$transects <- list()
    r$primary_transect <- NA_character_
  }
  r$marks <- empty_marks()
  r
}

# Measurements --------------------------------------------------------------------

#' Increment measurements for a reading
#'
#' One row per mark, ordered outward along each transect. Annuli are numbered
#' from the core; `increment_px` is the width of each annual increment (from
#' the previous annulus, or from the core for the first). Checks are listed
#' but not numbered and do not split increments. Millimetre columns are `NA`
#' unless the reading is calibrated.
#'
#' @param r A reading.
#' @return A data frame.
#' @export
increment_table <- function(r) {
  out <- data.frame(
    transect = character(), label = character(), primary = logical(),
    type = character(), annulus = integer(), distance_px = numeric(),
    increment_px = numeric(), distance_mm = numeric(), increment_mm = numeric(),
    x = numeric(), y = numeric(), stringsAsFactors = FALSE
  )
  m <- r$marks
  if (!nrow(m)) return(out)
  ppm <- px_per_mm(r)
  rows <- lapply(split(m, factor(m$transect, levels = unique(m$transect))), function(d) {
    d <- d[order(d$distance_px), , drop = FALSE]
    is_ann <- d$type == "annulus"
    annulus <- rep(NA_integer_, nrow(d))
    annulus[is_ann] <- seq_len(sum(is_ann))
    inc <- rep(NA_real_, nrow(d))
    inc[is_ann] <- diff(c(0, d$distance_px[is_ann]))
    id <- d$transect[1]
    data.frame(
      transect = id,
      label = r$transects[[id]]$label %||% "",
      primary = identical(id, r$primary_transect),
      type = d$type,
      annulus = annulus,
      distance_px = d$distance_px,
      increment_px = inc,
      distance_mm = d$distance_px / ppm,
      increment_mm = inc / ppm,
      x = d$x, y = d$y,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

#' Transect measurements for a reading
#'
#' One row per transect: total radius (core to edge), annulus count, the
#' marginal increment (last annulus to edge) and the marginal increment ratio
#' (marginal increment divided by the last complete increment).
#'
#' @param r A reading.
#' @return A data frame.
#' @export
transect_table <- function(r) {
  out <- data.frame(
    transect = character(), label = character(), primary = logical(),
    n_vertices = integer(), radius_px = numeric(), radius_mm = numeric(),
    n_annuli = integer(), n_checks = integer(), marginal_increment_px = numeric(),
    marginal_increment_mm = numeric(), mir = numeric(), stringsAsFactors = FALSE
  )
  if (!length(r$transects)) return(out)
  ppm <- px_per_mm(r)
  inc <- increment_table(r)
  rows <- lapply(r$transects, function(t) {
    cum <- polyline_cumlength(t$points)
    radius <- cum[length(cum)]
    a <- inc[inc$transect == t$id & inc$type == "annulus", , drop = FALSE]
    marginal <- mir <- NA_real_
    if (nrow(a) && nrow(t$points) >= 2) {
      last <- a$distance_px[nrow(a)]
      marginal <- radius - last
      if (a$increment_px[nrow(a)] > 0) mir <- marginal / a$increment_px[nrow(a)]
    }
    data.frame(
      transect = t$id, label = t$label %||% "",
      primary = identical(t$id, r$primary_transect),
      n_vertices = nrow(t$points), radius_px = radius, radius_mm = radius / ppm,
      n_annuli = nrow(a), n_checks = sum(inc$transect == t$id & inc$type == "check"),
      marginal_increment_px = marginal, marginal_increment_mm = marginal / ppm,
      mir = mir, stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

#' Age assigned by a reading
#'
#' The number of annuli on the primary transect, unless the reader has
#' overridden it. `NA` when nothing has been marked.
#'
#' @param r A reading.
#' @export
reading_age <- function(r) {
  if (isTRUE(r$age_override)) return(as.integer(r$age))
  if (!has_content(r)) return(NA_integer_)
  if (is.na(r$primary_transect)) return(0L)
  as.integer(sum(r$marks$transect == r$primary_transect & r$marks$type == "annulus"))
}

# Has the reader done anything? The scale, core and reference radius copied
# from the image's measurement don't count, so opening an image doesn't
# create a reading.
has_content <- function(r) {
  own <- Filter(function(t) !isTRUE(t$fixed), r$transects)
  measured <- any(vapply(r$transects, function(t) isTRUE(t$fixed), logical(1)))
  length(own) > 0 || nrow(r$marks) > 0 || isTRUE(r$age_override) ||
    (!measured && (nrow(r$core) > 0 || nrow(r$scale$points) > 0)) ||
    !is.na(r$edge_type) || !is.na(r$readability) || nzchar(r$comments)
}

#' One-row summary of a reading
#'
#' @param r A reading.
#' @return A one-row data frame.
#' @export
reading_summary <- function(r) {
  tt <- transect_table(r)
  pt <- tt[tt$primary, , drop = FALSE]
  one <- function(v) if (length(v)) v[1] else NA
  data.frame(
    image = r$image,
    fish_id = r$fish_id %||% NA_character_,
    otolith = r$otolith %||% NA_character_,
    preparation = r$preparation %||% NA_character_,
    reader = r$reader,
    read_type = r$read_type,
    read_number = r$read_number,
    age = reading_age(r),
    age_override = isTRUE(r$age_override),
    n_transects = length(r$transects),
    primary_transect = r$primary_transect %||% NA_character_,
    n_annuli_primary = as.integer(one(pt$n_annuli)),
    radius_mm = as.numeric(one(pt$radius_mm)),
    marginal_increment_mm = as.numeric(one(pt$marginal_increment_mm)),
    mir = as.numeric(one(pt$mir)),
    edge_type = r$edge_type %||% NA_character_,
    readability = r$readability %||% NA_integer_,
    px_per_mm = px_per_mm(r),
    comments = r$comments %||% "",
    created = r$created %||% NA_character_,
    modified = r$modified %||% NA_character_,
    computer_user = r$computer_user %||% NA_character_,
    schema_version = r$schema_version %||% NA_integer_,
    stringsAsFactors = FALSE
  )
}

# Persistence -----------------------------------------------------------------------

sanitize_name <- function(x) gsub("[^A-Za-z0-9._-]", "_", x)

#' Reading file name
#'
#' @param image,reader,read_type,read_number Identify the reading.
#' @export
reading_filename <- function(image, reader, read_type = "standard", read_number = 1L) {
  paste0(sanitize_name(image), "__", sanitize_name(reader), "__",
         sanitize_name(read_type), "-", as.integer(read_number), ".json")
}

#' Save and load readings
#'
#' @param r A reading.
#' @param dir A `readings` folder (e.g. `project$readings`).
#' @param image,reader,read_type,read_number Identify the reading to load.
#' @param path Path to a reading JSON file.
#' @return `save_reading()` returns the saved reading (with timestamps)
#'   invisibly. `load_reading()` returns a reading, or `NULL` if there is
#'   none. `load_readings()` returns a list of readings.
#' @name reading_io
NULL

#' @rdname reading_io
#' @export
save_reading <- function(r, dir) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  now <- now_iso()
  if (is.na(r$created %||% NA)) r$created <- now
  r$modified <- now
  out <- r
  out$transects <- unname(lapply(r$transects, function(t) {
    list(id = t$id, label = t$label %||% "", points = t$points, fixed = isTRUE(t$fixed))
  }))
  out$final_age <- reading_age(r)
  out$app_version <- as.character(utils::packageVersion("protonibea"))
  json <- jsonlite::toJSON(out, auto_unbox = TRUE, pretty = TRUE, dataframe = "rows",
                           na = "null", null = "null", digits = NA)
  path <- file.path(dir, reading_filename(r$image, r$reader, r$read_type, r$read_number))
  tmp <- paste0(path, ".tmp")
  writeLines(json, tmp, useBytes = TRUE)
  if (!file.rename(tmp, path)) {
    file.copy(tmp, path, overwrite = TRUE)
    unlink(tmp)
  }
  invisible(r)
}

#' @rdname reading_io
#' @export
read_reading_file <- function(path) {
  x <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  as_reading(migrate_reading(x))
}

#' @rdname reading_io
#' @export
load_reading <- function(dir, image, reader, read_type = "standard", read_number = 1L) {
  path <- file.path(dir, reading_filename(image, reader, read_type, read_number))
  if (!file.exists(path)) return(NULL)
  read_reading_file(path)
}

#' @rdname reading_io
#' @export
load_readings <- function(dir) {
  if (is.null(dir) || !dir.exists(dir)) return(list())
  files <- list.files(dir, pattern = "\\.json$", full.names = TRUE)
  out <- lapply(files, function(f) {
    tryCatch(read_reading_file(f), error = function(e) {
      warning("Could not read ", basename(f), ": ", conditionMessage(e), call. = FALSE)
      NULL
    })
  })
  Filter(Negate(is.null), out)
}

# Upgrade a parsed reading file to the current schema. Add a branch here
# whenever SCHEMA_VERSION is increased.
migrate_reading <- function(x) {
  v <- as.integer(x$schema_version %||% 1L)
  if (v > SCHEMA_VERSION) {
    stop("Reading was saved by a newer version of protonibea (schema ", v,
         "). Please update the package.", call. = FALSE)
  }
  # if (v < 2) { ...upgrade to 2...; v <- 2L }
  x$schema_version <- SCHEMA_VERSION
  x
}

# Conversion from parsed JSON (simplifyVector = FALSE: nested lists).
pts_from_json <- function(p) {
  if (is.null(p) || !length(p)) return(empty_points())
  if (!is.null(p$x)) return(point(p$x, p$y))
  point(vapply(p, function(q) as.numeric(q$x %||% NA), numeric(1)),
        vapply(p, function(q) as.numeric(q$y %||% NA), numeric(1)))
}

scalar <- function(x, default, cast = identity) {
  if (is.null(x) || !length(x)) return(default)
  v <- suppressWarnings(cast(x[[1]]))
  if (length(v) != 1 || is.na(v)) default else v
}

as_reading <- function(x) {
  r <- new_reading(
    image = scalar(x$image, NA_character_, as.character),
    reader = scalar(x$reader, NA_character_, as.character),
    fish_id = scalar(x$fish_id, NA_character_, as.character),
    otolith = scalar(x$otolith, NA_character_, as.character),
    preparation = scalar(x$preparation, NA_character_, as.character),
    read_type = scalar(x$read_type, "standard", as.character),
    read_number = scalar(x$read_number, 1L, as.integer)
  )
  r$computer_user <- scalar(x$computer_user, NA_character_, as.character)
  r$scale$points <- pts_from_json(x$scale$points)
  r$scale$length_mm <- scalar(x$scale$length_mm, 1, as.numeric)
  r <- update_calibration(r)
  r$core <- pts_from_json(x$core)
  for (t in x$transects %||% list()) {
    id <- as.character(t$id)
    r$transects[[id]] <- list(id = id, label = scalar(t$label, "", as.character),
                              points = pts_from_json(t$points),
                              fixed = isTRUE(as.logical(t$fixed %||% FALSE)))
  }
  r$primary_transect <- scalar(x$primary_transect, NA_character_, as.character)
  if (length(x$marks)) {
    r$marks <- data.frame(
      transect = vapply(x$marks, function(m) as.character(m$transect), character(1)),
      type = vapply(x$marks, function(m) as.character(m$type), character(1)),
      distance_px = vapply(x$marks, function(m) as.numeric(m$distance_px), numeric(1)),
      x = vapply(x$marks, function(m) as.numeric(m$x), numeric(1)),
      y = vapply(x$marks, function(m) as.numeric(m$y), numeric(1)),
      stringsAsFactors = FALSE
    )
  }
  r$age_override <- isTRUE(as.logical(x$age_override))
  r$age <- scalar(x$age, NA_integer_, as.integer)
  r$edge_type <- scalar(x$edge_type, NA_character_, as.character)
  r$readability <- scalar(x$readability, NA_integer_, as.integer)
  r$comments <- scalar(x$comments, "", as.character)
  r$created <- scalar(x$created, NA_character_, as.character)
  r$modified <- scalar(x$modified, NA_character_, as.character)
  r
}
