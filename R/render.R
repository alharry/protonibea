mark_colours <- c(core = "#ff3b30", transect = "#00c7ff", annulus = "#ffd60a",
                  check = "#ff6ad5", scale = "#34c759")

edge_labels <- c(opaque = "Opaque", narrow_translucent = "Narrow translucent",
                 wide_translucent = "Wide translucent")

#' Render an annotated otolith image
#'
#' Draws a reading on its image: the scale bar, core, transects (with the
#' edge marked), numbered annuli and checks, plus a caption strip describing
#' the fish and the reading.
#'
#' @param r A reading.
#' @param image_path Path to the image file.
#' @param file Optional output file (format from its extension, e.g. `.jpg`
#'   or `.png`).
#' @param fish Optional one-row data frame (or list) of fish metadata to
#'   include in the caption.
#' @param caption Add the caption strip?
#' @return A magick image, invisibly. Written to `file` if given.
#' @export
render_annotated <- function(r, image_path, file = NULL, fish = NULL, caption = TRUE) {
  img <- read_image(image_path)
  info <- magick::image_info(img)
  w <- info$width
  h <- info$height
  u <- max(w, h) / 1000 # size unit: 1 at 1000 px

  img <- magick::image_draw(img)
  on.exit(if (grDevices::dev.cur() > 1) grDevices::dev.off(), add = TRUE)
  halo <- function(x, y, col, lwd, ...) {
    graphics::lines(x, y, col = "#000000B0", lwd = lwd + 2 * u, ...)
    graphics::lines(x, y, col = col, lwd = lwd, ...)
  }
  label <- function(x, y, text, col, cex = 1.1 * u, pos = 4) {
    for (dx in c(-1, 1)) for (dy in c(-1, 1)) {
      graphics::text(x + dx * u, y + dy * u, text, col = "black", cex = cex, pos = pos, font = 2)
    }
    graphics::text(x, y, text, col = col, cex = cex, pos = pos, font = 2)
  }

  sp <- r$scale$points
  if (nrow(sp) == 2) {
    halo(sp$x, sp$y, mark_colours[["scale"]], lwd = 2.5 * u)
    if (is.finite(r$scale$length_mm)) {
      label(mean(sp$x), mean(sp$y) + 4 * u, paste(r$scale$length_mm, "mm"),
            mark_colours[["scale"]], pos = 1)
    }
  }

  for (t in r$transects) {
    p <- t$points
    halo(p$x, p$y, mark_colours[["transect"]], lwd = 1.5 * u, lty = 2)
    if (nrow(p) >= 2) {
      e <- p[nrow(p), ]
      graphics::points(e$x, e$y, pch = 21, bg = mark_colours[["transect"]], col = "black",
                       cex = 1.4 * u)
      lab <- if (nzchar(t$label %||% "")) paste0(t$id, " ", t$label) else t$id
      label(e$x, e$y, lab, mark_colours[["transect"]])
    }
  }

  inc <- increment_table(r)
  if (nrow(inc)) {
    ann <- inc[inc$type == "annulus", , drop = FALSE]
    chk <- inc[inc$type == "check", , drop = FALSE]
    graphics::points(chk$x, chk$y, pch = 23, bg = mark_colours[["check"]], col = "black",
                     cex = 1.2 * u)
    graphics::points(ann$x, ann$y, pch = 21, bg = mark_colours[["annulus"]], col = "black",
                     cex = 1.5 * u)
    if (nrow(ann)) label(ann$x, ann$y, ann$annulus, mark_colours[["annulus"]], pos = 3)
  }

  if (nrow(r$core)) {
    graphics::points(r$core$x, r$core$y, pch = 3, col = "black", cex = 2.4 * u, lwd = 5 * u)
    graphics::points(r$core$x, r$core$y, pch = 3, col = mark_colours[["core"]], cex = 2.4 * u,
                     lwd = 2.5 * u)
  }
  grDevices::dev.off()

  if (caption) {
    img <- magick::image_append(c(img, caption_strip(r, fish, w)), stack = TRUE)
  }
  if (!is.null(file)) {
    dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
    magick::image_write(img, file, format = tools::file_ext(file))
  }
  invisible(img)
}

caption_strip <- function(r, fish, width) {
  key <- if (is.null(fish) || !NROW(fish)) list() else as.list(fish_key_fields(as.data.frame(fish))[1, ])
  val <- function(x) if (is.null(x) || !length(x) || is.na(x[[1]]) || !nzchar(x[[1]])) NULL else x[[1]]
  part <- function(name, x) if (is.null(val(x))) NULL else paste0(name, ": ", val(x))
  edge <- val(r$edge_type)
  line1 <- paste(c(
    part("Fish", r$fish_id), val(key$species), val(key$length),
    part("Caught", key$date),
    part("Otolith", r$otolith), part("Preparation", r$preparation)
  ), collapse = "   |   ")
  line2 <- paste(c(
    paste0("Age: ", reading_age(r) %|NA|% "not assigned",
           if (isTRUE(r$age_override)) " (override)" else ""),
    part("Edge", if (!is.null(edge)) {
      if (edge %in% names(edge_labels)) edge_labels[[edge]] else edge
    }),
    part("Readability", r$readability),
    paste0("Reader: ", r$reader, " (", r$read_type, " ", r$read_number, ")"),
    part("Date", substr(r$modified %||% "", 1, 10)),
    paste0("Image: ", r$image)
  ), collapse = "   |   ")
  # Shrink the text if needed so the longer line fits the image width (bold
  # characters average about half the font size wide).
  size <- max(10, min(round(width / 60), floor(0.95 * width / (0.52 * max(nchar(c(line1, line2)))))))
  height <- round(size * 3.6)
  strip <- magick::image_blank(width, height, "white")
  strip <- magick::image_annotate(strip, line1, size = size, color = "black",
                                  location = paste0("+", round(size * 0.6), "+", round(size * 0.4)),
                                  weight = 700)
  magick::image_annotate(strip, line2, size = size, color = "grey20",
                         location = paste0("+", round(size * 0.6), "+", round(size * 1.9)))
}

`%|NA|%` <- function(x, y) if (is.null(x) || !length(x) || is.na(x)) y else x
