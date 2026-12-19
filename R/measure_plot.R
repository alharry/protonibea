# Plotting and checking measurements across a project: one row per measured
# image with the fish's details, a fitted relationship with a prediction
# band, and checks that point to calibration, linking or data-entry errors.

#' Measurements joined to fish details, ready to plot
#'
#' @param measurements Named list of measurements (see `load_measurements()`).
#' @param types The project's measurement types.
#' @param links Image links (optional): the current fish and otolith of each
#'   image, used instead of those saved with the measurement.
#' @param metadata Fish metadata (optional). Columns that are all numbers
#'   become numeric.
#' @return A data frame with `image`, `fish_id`, `otolith`, `preparation`, one
#'   numeric column per measurement type (named by its ID, in its unit),
#'   `px_per_mm`, and the fish's metadata columns. Attributes
#'   `measure_cols`, `fish_cols` (numeric metadata) and `group_cols` (columns
#'   with a few categories, for colouring) list the columns by use.
#' @export
measurement_plot_data <- function(measurements, types, links = NULL, metadata = NULL) {
  ids <- if (is.null(types)) character() else types$id
  rows <- lapply(measurements, function(m) {
    tb <- measurement_table(m, types)
    vals <- stats::setNames(as.list(tb$value), tb$id)
    data.frame(image = m$image, fish_id = m$fish_id %||% NA_character_,
               otolith = m$otolith %||% NA_character_,
               preparation = m$preparation %||% NA_character_,
               vals, px_per_mm = px_per_mm(m),
               check.names = FALSE, stringsAsFactors = FALSE)
  })
  d <- if (length(rows)) do.call(rbind, rows) else {
    as.data.frame(c(list(image = character(), fish_id = character(), otolith = character(),
                         preparation = character()),
                    stats::setNames(rep(list(numeric()), length(ids)), ids),
                    list(px_per_mm = numeric())),
                  check.names = FALSE, stringsAsFactors = FALSE)
  }
  rownames(d) <- NULL
  if (!is.null(links) && nrow(d) && nrow(links)) {
    i <- match(d$image, links$image)
    ok <- !is.na(i)
    d$fish_id[ok] <- links$fish_id[i[ok]]
    d$otolith[ok] <- links$otolith[i[ok]]
    d$preparation[ok] <- links$preparation[i[ok]]
  }
  fish_cols <- character()
  if (!is.null(metadata) && nrow(metadata)) {
    md <- metadata[!duplicated(metadata$fish_id), setdiff(names(metadata), setdiff(names(d), "fish_id")),
                   drop = FALSE]
    for (cl in setdiff(names(md), "fish_id")) {
      v <- md[[cl]]
      if (is.character(v)) {
        num <- suppressWarnings(as.numeric(v))
        if (any(!is.na(num)) && all(is.na(num) == (is.na(v) | !nzchar(trimws(v))))) v <- num
      }
      md[[cl]] <- v
      if (is.numeric(v)) fish_cols <- c(fish_cols, cl)
    }
    d <- cbind(d, md[match(d$fish_id, md$fish_id), setdiff(names(md), "fish_id"), drop = FALSE])
    rownames(d) <- NULL
  }
  group_cols <- Filter(function(cl) {
    v <- d[[cl]]
    !is.numeric(v) && !cl %in% c("image", "fish_id") &&
      length(unique(v[!is.na(v) & nzchar(v)])) %in% 2:8
  }, names(d))
  attr(d, "measure_cols") <- ids
  attr(d, "fish_cols") <- fish_cols
  attr(d, "group_cols") <- unlist(group_cols)
  d
}

#' Fit a relationship between two measurements, with a prediction band
#'
#' A straight line, or with `log = TRUE` a straight line on log scales (a
#' power curve, as for otolith weight against fish length). Points outside
#' the prediction band are flagged for checking.
#'
#' @param x,y Numeric vectors.
#' @param log Fit on log scales (only positive values are used).
#' @param level Coverage of the prediction band.
#' @return A list: `ok` (enough points to fit, at least 5), `n`, `coef`
#'   (intercept and slope, on log scales if `log`), `r2`, `line` (a data
#'   frame of `x`, `fit`, `lwr`, `upr` for drawing) and `outside` (logical,
#'   one per point; `NA` where a point wasn't used).
#' @export
fit_measurement <- function(x, y, log = FALSE, level = 0.95) {
  x <- as.numeric(x)
  y <- as.numeric(y)
  use <- is.finite(x) & is.finite(y) & (!log | (x > 0 & y > 0))
  out <- list(ok = FALSE, n = sum(use), coef = NULL, r2 = NA_real_, line = NULL,
              outside = rep(NA, length(x)))
  if (sum(use) < 5 || length(unique(x[use])) < 3) return(out)
  tf <- if (log) base::log else identity
  bt <- if (log) exp else identity
  fx <- tf(x[use])
  fy <- tf(y[use])
  fit <- stats::lm(fy ~ fx)
  pr <- stats::predict(fit, newdata = data.frame(fx = fx), interval = "prediction",
                       level = level)
  outside <- rep(NA, length(x))
  outside[use] <- fy < pr[, "lwr"] | fy > pr[, "upr"]
  gx <- seq(min(fx), max(fx), length.out = 100)
  gp <- stats::predict(fit, newdata = data.frame(fx = gx), interval = "prediction",
                       level = level)
  list(ok = TRUE, n = sum(use), coef = unname(stats::coef(fit)),
       r2 = suppressWarnings(summary(fit)$r.squared),
       line = data.frame(x = bt(gx), fit = bt(gp[, "fit"]), lwr = bt(gp[, "lwr"]),
                         upr = bt(gp[, "upr"])),
       outside = outside)
}

#' Flag images whose calibration is unlike the rest
#'
#' Images photographed at the same magnification have about the same pixels
#' per mm. An image whose value is within `tol` of no other image's is
#' flagged: a mistyped scale-bar length, a misplaced scale point or an
#' unusual magnification.
#'
#' @param px_per_mm Numeric vector, one per image.
#' @param tol Relative tolerance (0.05 = 5%).
#' @return Logical vector; `NA` where there is no calibration. Nothing is
#'   flagged with fewer than 3 calibrated images.
#' @export
scale_check <- function(px_per_mm, tol = 0.05) {
  v <- as.numeric(px_per_mm)
  out <- rep(NA, length(v))
  ok <- which(is.finite(v) & v > 0)
  if (length(ok) < 3) {
    out[ok] <- FALSE
    return(out)
  }
  for (i in ok) {
    others <- v[setdiff(ok, i)]
    out[i] <- !any(abs(others - v[i]) / v[i] <= tol)
  }
  out
}

#' Checks on a project's measurements
#'
#' @param d Plot data from [measurement_plot_data()].
#' @param types The project's measurement types.
#' @param side_tol Relative difference between the left and right otoliths'
#'   reference radius (same fish and preparation) that is flagged.
#' @return A data frame with `image`, `fish_id`, `check` and `detail`, one row
#'   per problem.
#' @export
measurement_checks <- function(d, types, side_tol = 0.1) {
  out <- list()
  add <- function(i, check, detail) {
    out[[length(out) + 1]] <<- data.frame(image = d$image[i], fish_id = d$fish_id[i],
                                          check = check, detail = detail,
                                          stringsAsFactors = FALSE)
  }
  if (!nrow(d)) {
    return(data.frame(image = character(), fish_id = character(), check = character(),
                      detail = character()))
  }
  med <- stats::median(d$px_per_mm, na.rm = TRUE)
  for (i in which(is.na(d$px_per_mm))) add(i, "No scale bar", "Not calibrated, so nothing is in mm.")
  sc <- scale_check(d$px_per_mm)
  for (i in which(sc %in% TRUE)) {
    add(i, "Unusual calibration",
        sprintf("%.1f px/mm, unlike any other image (median %.1f). Check the scale bar length and ends.",
                d$px_per_mm[i], med))
  }
  if (!is.null(types)) {
    req <- types$id[types$required]
    for (i in seq_len(nrow(d))) {
      miss <- req[is.na(unlist(d[i, req, drop = TRUE]))]
      if (length(miss) && length(miss) < length(req)) {
        add(i, "Required measurement missing",
            paste(types$label[match(miss, types$id)], collapse = ", "))
      }
    }
    ref <- types$id[types$reference]
    if (length(ref) && ref %in% names(d)) {
      key <- paste(d$fish_id, d$preparation)
      for (k in unique(key[duplicated(key)])) {
        idx <- which(key == k & !is.na(d[[ref]]))
        sides <- tolower(d$otolith[idx])
        l <- idx[sides == "left"]
        r <- idx[sides == "right"]
        if (length(l) && length(r)) {
          a <- d[[ref]][l[1]]
          b <- d[[ref]][r[1]]
          if (abs(a - b) / max(a, b) > side_tol) {
            msg <- sprintf("%s: left %.3f, right %.3f (%.0f%% apart). Wrong link or measurement?",
                           types$label[types$reference], a, b, 100 * abs(a - b) / max(a, b))
            add(l[1], "Left and right differ", msg)
            add(r[1], "Left and right differ", msg)
          }
        }
      }
    }
  }
  if (!length(out)) return(measurement_checks(d[0, , drop = FALSE], types))
  do.call(rbind, out)
}
