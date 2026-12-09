skip_if_not_installed("magick")

test_that("profiles sample image intensity along a transect", {
  m <- matrix(rep(1:20, each = 10), nrow = 10) # intensity = column index
  pr <- transect_profile(m, data.frame(x = c(2.5, 12.5), y = c(5, 5)), width = 3)
  expect_equal(nrow(pr), 11)
  expect_equal(pr$intensity, 3:13)
})

test_that("export_project writes tables and annotated images", {
  path <- example_project(tempfile())
  p <- open_project(path)
  r <- new_reading("F001_section.jpg", "R1", fish_id = "F001", otolith = "left",
                   preparation = "section")
  r <- add_scale_point(r, 970, 940)
  r <- add_scale_point(r, 1320, 940)
  r <- set_core(r, 660, 500)
  r <- new_transect(r)
  r <- add_transect_point(r, "T1", 900, 500)
  r <- add_transect_point(r, "T1", 1180, 560)
  r <- add_mark(r, 760, 500)
  r <- add_mark(r, 850, 500)
  r$edge_type <- "opaque"
  save_reading(r, p$readings)

  files <- export_project(p)
  expect_true(all(file.exists(files)))
  rd <- read.csv(file.path(p$exports, "readings.csv"))
  expect_equal(rd$age, 2)
  expect_equal(rd$length_mm, 612) # joined from metadata
  inc <- read.csv(file.path(p$exports, "increments.csv"))
  expect_equal(inc$annulus, 1:2)
  expect_equal(inc$distance_mm, c(100, 190) / 350, tolerance = 1e-6)
  prof <- read.csv(file.path(p$exports, "profiles.csv"))
  expect_gt(nrow(prof), 400)
  img <- file.path(p$exports, "annotated", "F001_section.jpg__R1__standard-1.jpg")
  expect_true(file.exists(img))
  info <- magick::image_info(magick::image_read(img))
  expect_equal(info$width, 1400)
  expect_gt(info$height, 1000) # caption strip added
})

test_that("TIFF images are converted for display", {
  path <- example_project(tempfile())
  name <- convert_for_browser(file.path(path, "images", "F003_whole.tif"), tempfile())
  expect_match(name, "\\.png$")
})
