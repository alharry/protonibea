# Images flagged for retaking ---------------------------------------------------
#
# A flag says the photo itself is poor (focus, lighting, ...) and the otolith
# should be photographed again. It is about the image, not the otolith, so it
# is kept in its own file (image_flags.csv) and never added to readings,
# measurements or exports.

flag_columns <- c("image", "reason", "note", "flagged_by", "flagged_at")

#' Reasons an image can be flagged for retaking
#' @export
flag_reasons <- c("Out of focus", "Poor lighting", "Glare or bubbles", "Wrong magnification",
                  "Cropped or incomplete", "Other")

#' Images flagged for retaking
#'
#' A flagged image is a poor photo that should be taken again. Flags are
#' kept in `image_flags.csv` in the project folder, one row per image, and
#' are separate from readings and measurements.
#'
#' @param project A project from [open_project()].
#' @param image Image file name.
#' @param reason One of [flag_reasons].
#' @param note Optional free text.
#' @param flagged_by Who flagged it (usually the reader ID).
#' @return `read_image_flags()`: a data frame with columns `image`,
#'   `reason`, `note`, `flagged_by` and `flagged_at`. `flag_image()` and
#'   `unflag_image()` return the updated table invisibly. `retake_list()`
#'   adds each image's `fish_id`, `otolith` and `preparation`.
#' @export
read_image_flags <- function(project) {
  f <- flags_file(project)
  d <- read_csv_chr(f, flag_columns)[, flag_columns, drop = FALSE]
  d$note[is.na(d$note)] <- ""
  d[order(d$image), , drop = FALSE]
}

#' @rdname read_image_flags
#' @export
flag_image <- function(project, image, reason, note = "", flagged_by = NA_character_) {
  stopifnot(is.character(image), length(image) == 1, nzchar(image))
  if (!reason %in% flag_reasons) {
    stop("reason must be one of: ", paste(flag_reasons, collapse = ", "), call. = FALSE)
  }
  note <- gsub("[\r\n]+", " ", trimws(note %||% ""))
  d <- read_image_flags(project)
  new <- data.frame(image = image, reason = reason, note = note,
                    flagged_by = flagged_by %||% NA_character_,
                    flagged_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
                    stringsAsFactors = FALSE)
  write_image_flags(project, rbind(d[d$image != image, , drop = FALSE], new))
}

#' @rdname read_image_flags
#' @export
unflag_image <- function(project, image) {
  d <- read_image_flags(project)
  write_image_flags(project, d[d$image != image, , drop = FALSE])
}

#' @rdname read_image_flags
#' @export
retake_list <- function(project) {
  d <- read_image_flags(project)
  lk <- read_links(project)
  i <- match(d$image, lk$image)
  out <- data.frame(image = d$image, fish_id = lk$fish_id[i], otolith = lk$otolith[i],
                    preparation = lk$preparation[i], d[, -1, drop = FALSE],
                    stringsAsFactors = FALSE)
  rownames(out) <- NULL
  out
}

flags_file <- function(project) project$flags %||% file.path(project$root, "image_flags.csv")

write_image_flags <- function(project, d) {
  f <- flags_file(project)
  d <- d[order(d$image), flag_columns, drop = FALSE]
  tmp <- paste0(f, ".tmp")
  utils::write.csv(d, tmp, row.names = FALSE, na = "")
  if (!file.rename(tmp, f)) stop("Could not write ", f, call. = FALSE)
  invisible(read_image_flags(project))
}
