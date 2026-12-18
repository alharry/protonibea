calibrated <- function() {
  m <- new_measurement("a.jpg", fish_id = "F1")
  m <- add_scale_point(m, 0, 0)
  m <- add_scale_point(m, 100, 0)
  set_scale_length(m, 1)
}

test_that("measurement types are checked and kept in the project", {
  p <- create_project(file.path(tempfile(), "types"))
  expect_null(read_measurement_types(p))
  ty <- starter_measurement_types("whole")
  write_measurement_types(p, ty)
  back <- read_measurement_types(p)
  expect_equal(back$id, ty$id)
  expect_equal(sum(back$reference), 1)
  expect_type(back$required, "logical")
  bad <- ty
  bad$kind[2] <- "circle"
  expect_error(write_measurement_types(p, bad), "Unknown measurement kind")
  two <- ty
  two$kind[2] <- "radius"
  two$reference[2] <- TRUE
  expect_error(write_measurement_types(p, two), "Only one")
  expect_equal(measurement_id("Sulcus length (mm)", "sulcus_length_mm"), "sulcus_length_mm_2")
})

test_that("radius, line, path and value measurements", {
  ty <- starter_measurement_types("sectioned")
  m <- calibrated()
  expect_error(measure_point(m, "ventral_radius", "radius", 10, 10), "core")
  m <- measure_core(m, 50, 50)
  m <- measure_point(m, "ventral_radius", "radius", 50, 250)
  m <- measure_point(m, "section_height", "line", 50, 0)
  m <- measure_point(m, "section_height", "line", 50, 300)
  m <- set_measurement_value(m, "otolith_weight", "0.4856")
  tb <- measurement_table(m, ty)
  expect_equal(tb$value, c(2, NA, 3, 0.4856))
  # A third click on a line starts it again.
  m2 <- measure_point(m, "section_height", "line", 0, 0)
  expect_equal(nrow(m2$lines$section_height$points), 1)
  expect_false(measurement_table(m2, ty)$done[3])
  # A path adds vertices.
  p <- measure_point(m, "curve", "path", 0, 0)
  p <- measure_point(p, "curve", "path", 30, 40)
  p <- measure_point(p, "curve", "path", 30, 140)
  expect_equal(polyline_length(p$lines$curve$points), 150)
  # Moving the core moves radii, not lines.
  m3 <- measure_core(m, 60, 50)
  expect_equal(m3$lines$ventral_radius$points$x[1], 60)
  expect_equal(m3$lines$section_height$points$x, c(50, 50))
  expect_null(set_measurement_value(m, "otolith_weight", NA)$values$otolith_weight)
})

test_that("an image is ready to annotate once calibrated with core and reference radius", {
  ty <- starter_measurement_types("sectioned")
  expect_equal(measurement_problems(NULL, ty), "not measured yet")
  m <- new_measurement("a.jpg")
  expect_equal(measurement_problems(m, ty), c("scale bar", "core", "ventral radius"))
  m <- calibrated()
  m <- measure_core(m, 50, 50)
  expect_false(measurement_ready(m, ty))
  m <- measure_point(m, "ventral_radius", "radius", 50, 250)
  expect_true(measurement_ready(m, ty))
  expect_true(measurement_complete(m, ty))
  ty$required[ty$id == "otolith_weight"] <- TRUE
  expect_false(measurement_complete(m, ty))
  no_ref <- ty
  no_ref$reference <- FALSE
  expect_match(measurement_problems(m, no_ref), "reference radius")
})

test_that("remove_nearest_measured removes points but never the core end of a radius", {
  m <- measure_core(calibrated(), 50, 50)
  m <- measure_point(m, "ventral_radius", "radius", 50, 250)
  same <- remove_nearest_measured(m, 50, 52, tol = 1)
  expect_identical(same, m)
  gone <- remove_nearest_measured(m, 50, 249, tol = 5)
  expect_null(gone$lines$ventral_radius)
  core_gone <- remove_nearest_measured(m, 51, 51, tol = 5)
  expect_equal(nrow(core_gone$core), 0)
})

test_that("measurements round-trip through JSON and refresh by modification time", {
  ty <- starter_measurement_types("sectioned")
  dir <- tempfile()
  m <- measure_core(calibrated(), 50, 50)
  m <- measure_point(m, "ventral_radius", "radius", 50, 250)
  m <- set_measurement_value(m, "otolith_weight", 0.5)
  m$condition <- c("chipped", "off_core")
  save_measurement(m, dir)
  back <- load_measurement(dir, "a.jpg")
  for (f in c("scale", "core", "lines", "values", "condition")) expect_equal(back[[f]], m[[f]])
  expect_false(is.na(back$modified))
  expect_null(load_measurement(dir, "none.jpg"))
  ms <- refresh_measurements(dir)
  expect_named(ms, "a.jpg")
  expect_identical(refresh_measurements(dir, ms), ms)
  unlink(file.path(dir, measurement_filename("a.jpg")))
  expect_length(refresh_measurements(dir, ms), 0)
  tab <- measurements_table(list(a.jpg = m), ty)
  expect_equal(tab$ventral_radius_mm, 2)
  expect_equal(tab$otolith_weight_g, 0.5)
  expect_equal(tab$condition, "chipped;off_core")
})

test_that("readings take scale, core and reference radius from the measurement", {
  ty <- starter_measurement_types("sectioned")
  p <- create_project(file.path(tempfile(), "apply"))
  m <- measure_core(calibrated(), 50, 50)
  m <- measure_point(m, "ventral_radius", "radius", 50, 250)
  r <- apply_measurement(new_reading("a.jpg", "R1"), m, ty)
  expect_equal(px_per_mm(r), 100)
  expect_equal(names(r$transects), "R")
  expect_true(r$transects$R$fixed)
  expect_equal(r$primary_transect, "R")
  # Opening a measured image is not yet a reading.
  expect_false(has_content(r))
  expect_true(is.na(reading_age(r)))
  r <- add_mark(r, 51, 150)
  expect_equal(reading_age(r), 1L)
  r <- new_transect(r)
  r <- add_transect_point(r, "T1", 150, 150)
  expect_error(remove_transect(r, "R"), "reference radius")
  expect_identical(remove_nearest(r, 50, 250, tol = 5, keep = c("core", "scale")), r)
  cleared <- clear_marks(r, keep_measured = TRUE)
  expect_equal(names(cleared$transects), "R")
  expect_equal(nrow(cleared$core), 1)

  save_reading(r, p$readings)
  m2 <- measure_core(m, 60, 50)
  expect_equal(update_reading_measurements(p, m2, ty), 1L)
  back <- load_reading(p$readings, "a.jpg", "R1")
  expect_equal(back$core$x, 60)
  expect_equal(back$transects$R$points$x[1], 60)
  expect_equal(back$transects$T1$points$x[1], 60)
  expect_true(back$transects$R$fixed)
  expect_equal(update_reading_measurements(p, m2, ty), 0L)
})

test_that("a project's list is chosen from the catalogue plus its own", {
  cat <- measurement_catalogue()
  expect_true(all(starter_measurement_types("sectioned")$id %in% cat$id))
  expect_true(all(starter_measurement_types("whole")$id %in% cat$id))
  expect_false(anyDuplicated(cat$id) > 0)
  pool <- rbind(cat, data.frame(id = "core_to_a1", label = "Core to A1", kind = "radius",
                                unit = "mm", preparation = "own", description = ""))
  ty <- choose_measurement_types(pool, c("otolith_weight", "core_to_a1", "ventral_radius"),
                                 reference = "ventral_radius", required = "otolith_weight")
  expect_equal(ty$id, c("ventral_radius", "otolith_weight", "core_to_a1"))
  expect_equal(ty$required, c(TRUE, TRUE, FALSE))
  expect_equal(ty$reference, c(TRUE, FALSE, FALSE))
  expect_error(choose_measurement_types(pool, character(), "x"), "at least one")
  expect_error(choose_measurement_types(pool, "ventral_radius", "dorsal_radius"), "reference")
  expect_error(choose_measurement_types(pool, c("otolith_weight"), "otolith_weight"), "radius")
})

test_that("clear_measurement removes everything taken on the image", {
  m <- measure_core(calibrated(), 50, 50)
  m <- measure_point(m, "ventral_radius", "radius", 50, 250)
  m <- set_measurement_value(m, "otolith_weight", 0.5)
  m$comments <- "keep"
  cl <- clear_measurement(m)
  expect_equal(nrow(cl$scale$points), 0)
  expect_true(is.na(px_per_mm(cl)))
  expect_equal(nrow(cl$core), 0)
  expect_length(cl$lines, 0)
  expect_length(cl$values, 0)
  expect_equal(cl$comments, "keep")
  expect_null(remove_measurement(m, "ventral_radius")$lines$ventral_radius)
})
