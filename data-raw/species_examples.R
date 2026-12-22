# Labelled example images for the built-in species (Species tab).
#
# Run from the package folder with the species and the source image's path:
#   Rscript data-raw/species_examples.R bluenose path/to/source.tif
#   Rscript data-raw/species_examples.R barramundi path/to/source.tif
# Coordinates are pixels in the source image (origin top left).

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 2) stop("Give the species and the source image path.")

# A label on a dark box, so it reads over a bright otolith. strheight() is
# unreliable on magick's image device, so the box height is fixed.
example_label <- function(x, y, text, col, cex = 1.3) {
  w <- graphics::strwidth(text, cex = cex, font = 2)
  h <- 26 * cex / 1.4
  graphics::rect(x - 6, y - h / 2 - 6, x + w + 6, y + h / 2 + 6,
                 col = grDevices::adjustcolor("black", 0.65), border = NA)
  graphics::text(x, y, text, col = col, adj = c(0, 0.5), font = 2, cex = cex)
}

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

# Barramundi: a transverse section through the core, proximal (sulcus) side
# up, ventral to the left. The reference radius runs from the core along the
# ventral side of the sulcus acusticus to the proximal edge.
barramundi_example <- function(src, out) {
  img <- magick::image_orient(magick::image_read(src)[1])
  core <- c(838, 648)       # where the lines from the sulcus floor converge
  ventral <- c(640, 332)    # proximal edge of the ventral lobe, beside the sulcus
  crop <- c(x = 80, y = 150, w = 1720, h = 760)

  img <- magick::image_crop(img, sprintf("%dx%d+%d+%d", crop[["w"]], crop[["h"]],
                                         crop[["x"]], crop[["y"]]))
  shift <- function(p) c(p[1] - crop[["x"]], p[2] - crop[["y"]])
  core <- shift(core); ventral <- shift(ventral)

  img <- magick::image_draw(img)
  graphics::segments(core[1], core[2], ventral[1], ventral[2], col = "#3fa9f5", lwd = 4.5, lty = 2)
  graphics::points(core[1], core[2], pch = 3, col = "#ff4d4d", cex = 3, lwd = 4)
  graphics::points(ventral[1], ventral[2], pch = 16, col = "#3fa9f5", cex = 1.7)

  example_label(core[1] + 60, core[2] + 120, "Core", "#ff6b6b", cex = 1.6)
  graphics::segments(core[1] + 55, core[2] + 104, core[1] + 8, core[2] + 8,
                     col = "#ff6b6b", lwd = 2.5)
  example_label(60, 36, "Ventral radius (reference): core along the ventral",
                "#5cb8ff", cex = 1.6)
  example_label(60, 78, "side of the sulcus acusticus to the edge", "#5cb8ff", cex = 1.6)
  graphics::segments(ventral[1] - 40, 98, ventral[1] - 6, ventral[2] - 10,
                     col = "#5cb8ff", lwd = 2.5)
  example_label(700, 235, "Sulcus acusticus", "white", cex = 1.4)

  # Orientation.
  ox <- 1080; oy <- 735
  graphics::arrows(ox, oy, ox - 80, oy, col = "white", lwd = 3, length = 0.14)
  graphics::arrows(ox, oy, ox, oy - 80, col = "white", lwd = 3, length = 0.14)
  graphics::text(ox - 90, oy, "Ventral", col = "white", adj = c(1, 0.5), cex = 1.4)
  graphics::text(ox + 12, oy - 82, "Proximal", col = "white", adj = c(0, 0.5), cex = 1.4)
  grDevices::dev.off()
  img <- magick::image_scale(img, "1400")
  magick::image_write(img, out, format = "jpeg", quality = 88)
  invisible(out)
}

switch(args[1],
  bluenose = bluenose_example(
    args[2], "inst/species/eleutheronema_tetradactylum/examples/whole_proximal.jpg"),
  barramundi = barramundi_example(
    args[2], "inst/species/lates_calcarifer/examples/transverse_section.jpg"),
  stop("Unknown species '", args[1], "'.")
)
