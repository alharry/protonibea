# Labelled example images for the built-in species (Species tab).
#
# Run from the package folder with the source image's path:
#   Rscript data-raw/species_examples.R path/to/source.tif
# Coordinates are pixels in the source image (origin top left).

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 1) stop("Give the source image path.")

# Bluenose salmon: a right otolith, whole, proximal surface (anterior left,
# dorsal up), marked up after Ballagh et al. (2012, Fig. 3).
bluenose_example <- function(src, out) {
  img <- magick::image_orient(magick::image_read(src)[1])
  core <- c(710, 590)       # nucleus: where the radial striations converge
  tip <- c(1140, 480)       # furthest point on the posterior end: reference axis
  axis_end <- c(1092, 612)  # measurement axis: posterior edge where annuli are clearer
  read_dorsal <- c(860, 442) # read area: wedge on the posterior end
  read_ventral <- c(880, 790)
  crop <- c(x = 200, y = 360, w = 1000, h = 490)

  img <- magick::image_crop(img, sprintf("%dx%d+%d+%d", crop[["w"]], crop[["h"]],
                                         crop[["x"]], crop[["y"]]))
  shift <- function(p) c(p[1] - crop[["x"]], p[2] - crop[["y"]])
  core <- shift(core); tip <- shift(tip); axis_end <- shift(axis_end)
  read_dorsal <- shift(read_dorsal); read_ventral <- shift(read_ventral)

  img <- magick::image_draw(img)
  # Read area.
  for (p in list(read_dorsal, read_ventral)) {
    graphics::segments(core[1], core[2], p[1], p[2], col = "white", lwd = 2.5)
  }
  graphics::segments(core[1], core[2], tip[1], tip[2], col = "#3fa9f5", lwd = 4, lty = 2)
  graphics::segments(core[1], core[2], axis_end[1], axis_end[2], col = "#ffd43b", lwd = 4)
  graphics::points(core[1], core[2], pch = 3, col = "#ff4d4d", cex = 3, lwd = 4)
  graphics::points(tip[1], tip[2], pch = 16, col = "#3fa9f5", cex = 1.6)
  graphics::points(axis_end[1], axis_end[2], pch = 16, col = "#ffd43b", cex = 1.4)

  # Labels on a dark box, so they read over the bright otolith.
  lab <- function(x, y, text, col, cex = 1.3) {
    w <- graphics::strwidth(text, cex = cex, font = 2)
    h <- 26 * cex / 1.4 # strheight() is unreliable on the flipped image device
    graphics::rect(x - 6, y - h / 2 - 6, x + w + 6, y + h / 2 + 6,
                   col = grDevices::adjustcolor("black", 0.65), border = NA)
    graphics::text(x, y, text, col = col, adj = c(0, 0.5), font = 2, cex = cex)
  }
  lab(core[1] - 150, core[2] + 50, "Core (nucleus)", "#ff6b6b")
  graphics::segments(core[1] - 40, core[2] + 38, core[1] - 8, core[2] + 8,
                     col = "#ff6b6b", lwd = 2)
  lab(560, 40, "Reference axis: core to the furthest", "#5cb8ff")
  lab(560, 72, "point on the posterior end", "#5cb8ff")
  graphics::segments(700, 88, 760, 166, col = "#5cb8ff", lwd = 2)
  lab(600, 430, "Measurement axis (only where annuli on", "#ffd43b")
  lab(600, 462, "the reference axis are ambiguous)", "#ffd43b")
  graphics::segments(800, 412, 830, 250, col = "#ffd43b", lwd = 2)
  lab(300, 130, "Read area (white lines)", "white")

  # Orientation for a right otolith, proximal surface up.
  ox <- 150; oy <- 450
  graphics::arrows(ox, oy, ox - 70, oy, col = "white", lwd = 3, length = 0.12)
  graphics::arrows(ox, oy, ox, oy - 70, col = "white", lwd = 3, length = 0.12)
  graphics::text(ox - 76, oy, "Anterior", col = "white", adj = c(1, 0.5), cex = 1.1)
  graphics::text(ox, oy - 86, "Dorsal", col = "white", cex = 1.1)
  grDevices::dev.off()
  magick::image_write(img, out, format = "jpeg", quality = 88)
  invisible(out)
}

bluenose_example(args[1],
                 "inst/species/eleutheronema_tetradactylum/examples/whole_proximal.jpg")
