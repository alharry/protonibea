# Builds the example project in inst/extdata/example_project with synthetic
# otolith images. Run from the package root: Rscript data-raw/example_project.R
library(magick)

out <- "inst/extdata/example_project"
dir.create(file.path(out, "images"), recursive = TRUE, showWarnings = FALSE)

synthetic_otolith <- function(file, age, seed, aspect = 0.62, section = FALSE,
                              w = 1400, h = 1000, px_per_mm = 350) {
  set.seed(seed)
  tmp <- tempfile(fileext = ".png")
  png(tmp, width = w, height = h, bg = "#1c1c1c")
  par(mar = c(0, 0, 0, 0))
  plot.new()
  plot.window(c(0, w), c(h, 0), xaxs = "i", yaxs = "i")
  cx <- w * 0.47; cy <- h * 0.5
  R <- if (section) w * 0.40 else w * 0.36
  # Increment widths decline with age (von Bertalanffy-like)
  inc <- 0.32 * exp(-0.28 * (seq_len(age) - 1))
  ann <- cumsum(inc) / (sum(inc) + 0.06) # annulus radii as fraction of R
  theta <- seq(0, 2 * pi, length.out = 400)
  wobble <- 1 + 0.04 * sin(3 * theta + seed) + 0.03 * sin(7 * theta)
  shape <- function(f) {
    x <- cx + f * R * cos(theta) * wobble
    y <- cy + f * R * aspect * sin(theta) * wobble * (if (section) 1 + 0.35 * (1 + cos(theta)) * f else 1)
    list(x = x, y = y)
  }
  # Outer otolith, then alternating bands from outside in
  edges <- c(1, rev(ann), 0.07)
  for (i in seq_along(edges)) {
    s <- shape(edges[i])
    opaque <- i %% 2 == 0
    col <- if (i == 1) "#d9d2c3" else if (opaque) "#ece6d8" else "#9c9384"
    polygon(s$x, s$y, col = col, border = NA)
    # translucent zone (annulus) just inside each opaque band edge
    if (i > 1 && i < length(edges)) {
      s2 <- shape(edges[i] - 0.025)
      polygon(s$x, s$y, col = "#6f675b", border = NA)
      polygon(s2$x, s2$y, col = if (opaque) "#ece6d8" else "#d9d2c3", border = NA)
    }
  }
  s <- shape(0.04); polygon(s$x, s$y, col = "#5a5246", border = NA)
  # Scale bar: 1 mm
  x0 <- w - 80 - px_per_mm; y0 <- h - 60
  rect(x0, y0 - 6, x0 + px_per_mm, y0 + 6, col = "white", border = NA)
  text(x0 + px_per_mm / 2, y0 - 30, "1 mm", col = "white", cex = 2.2)
  dev.off()
  img <- image_read(tmp) |>
    image_flatten() |>
    image_noise("gaussian") |>
    image_blur(radius = 3, sigma = 2.5)
  fmt <- switch(tools::file_ext(file), jpg = "jpeg", tif = "tiff", tools::file_ext(file))
  image_write(img, file, format = fmt, quality = 85, compression = if (fmt == "tiff") "LZW")
}

synthetic_otolith(file.path(out, "images", "F001_whole.jpg"), age = 4, seed = 1)
synthetic_otolith(file.path(out, "images", "F001_section.jpg"), age = 4, seed = 2,
                  section = TRUE, aspect = 0.45)
synthetic_otolith(file.path(out, "images", "F002_section.jpg"), age = 7, seed = 3,
                  section = TRUE, aspect = 0.45)
synthetic_otolith(file.path(out, "images", "F003_whole.tif"), age = 2, seed = 4,
                  w = 1000, h = 750, px_per_mm = 300)

write.csv(data.frame(
  fish_id = c("F001", "F002", "F003", "F004"),
  species = "Protonibea diacanthus",
  length_mm = c(612, 948, 455, 703),
  length_type = "TL",
  sex = c("F", "M", "F", NA),
  capture_date = c("2025-03-14", "2025-04-02", "2025-04-02", "2025-05-20"),
  location = c("Kimberley", "Kimberley", "Pilbara", "Pilbara")
), file.path(out, "metadata.csv"), row.names = FALSE, na = "")

write.csv(data.frame(reader_id = c("R1", "R2"), name = c("Reader One", "Reader Two")),
          file.path(out, "readers.csv"), row.names = FALSE)

write.csv(data.frame(
  image = c("F001_section.jpg", "F001_whole.jpg"),
  fish_id = "F001", otolith = c("left", "right"), preparation = c("section", "whole"),
  linked_by = "R1", linked_at = "2026-01-01T00:00:00+0800"
), file.path(out, "image_links.csv"), row.names = FALSE)

writeLines('{\n  "name": "Example project",\n  "schema_version": 1\n}',
           file.path(out, "protonibea.json"))

# Measurements: the project's list and one measured image, so the example can
# be annotated straight away. Needs the package loaded (devtools::load_all()).
p <- list(root = out)
protonibea::write_measurement_types(p, protonibea::starter_measurement_types("sectioned"))
m <- protonibea::new_measurement("F001_section.jpg", fish_id = "F001", otolith = "left",
                                 preparation = "section")
m <- protonibea::add_scale_point(m, 970, 940)
m <- protonibea::add_scale_point(m, 1320, 940)
m <- protonibea::set_scale_length(m, 1)
m <- protonibea::measure_core(m, 658, 500)
m <- protonibea::measure_point(m, "ventral_radius", "radius", 1236, 500)
m <- protonibea::set_measurement_value(m, "otolith_weight", 0.412)
m$measured_by <- "R1"
m$computer_user <- NA_character_
protonibea::save_measurement(m, file.path(out, "measurements"))
