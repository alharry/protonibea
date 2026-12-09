test_that("scale bar calibrates the reading", {
  r <- example_reading()
  expect_equal(px_per_mm(r), 50)
  r <- set_scale_length(r, 0.5)
  expect_equal(px_per_mm(r), 100)
  r <- add_scale_point(r, 0, 0) # third click starts a new bar
  expect_true(is.na(px_per_mm(r)))
})

test_that("marks snap to the transect and are measured along it", {
  r <- example_reading()
  inc <- increment_table(r)
  expect_equal(inc$type, c("annulus", "check", "annulus"))
  expect_equal(inc$annulus, c(1L, NA, 2L))
  expect_equal(inc$distance_px, c(30, 45, 60))
  expect_equal(inc$y, c(0, 0, 0))
  expect_equal(inc$increment_px, c(30, NA, 30))
  expect_equal(inc$distance_mm, c(0.6, 0.9, 1.2))
  expect_equal(reading_age(r), 2L)
})

test_that("transect summary gives radius and marginal increment", {
  tt <- transect_table(example_reading())
  expect_equal(tt$radius_px, 100)
  expect_equal(tt$radius_mm, 2)
  expect_equal(tt$n_annuli, 2L)
  expect_equal(tt$n_checks, 1L)
  expect_equal(tt$marginal_increment_px, 40)
  expect_equal(tt$mir, 40 / 30)
})

test_that("curved transects measure along the polyline", {
  r <- new_reading("i", "R")
  r <- set_core(r, 0, 0)
  r <- new_transect(r)
  r <- add_transect_point(r, "T1", 10, 0)
  r <- add_transect_point(r, "T1", 10, 10)
  r <- add_mark(r, 11, 4)
  expect_equal(increment_table(r)$distance_px, 14)
})

test_that("moving the core moves transects and re-snaps marks", {
  r <- example_reading()
  r <- set_core(r, 10, 0)
  expect_equal(r$transects$T1$points$x[1], 10)
  expect_equal(sort(r$marks$distance_px), c(20, 35, 50))
})

test_that("remove_nearest removes marks, vertices and transects", {
  r <- example_reading()
  r2 <- remove_nearest(r, 31, 1, tol = 5)
  expect_equal(nrow(r2$marks), 2)
  expect_identical(remove_nearest(r, 500, 500, tol = 5), r)
  # Removing the only non-core vertex removes the transect and its marks
  r3 <- remove_nearest(r, 100, 0, tol = 5)
  expect_length(r3$transects, 0)
  expect_equal(nrow(r3$marks), 0)
  expect_true(is.na(r3$primary_transect))
})

test_that("primary transect gives the age; override wins", {
  r <- example_reading()
  r <- new_transect(r)
  r <- add_transect_point(r, "T2", 0, 100)
  r <- add_mark(r, 1, 50, transect = "T2")
  expect_equal(reading_age(r), 2L)
  r <- set_primary_transect(r, "T2")
  expect_equal(reading_age(r), 1L)
  r$age_override <- TRUE
  r$age <- 5L
  expect_equal(reading_age(r), 5L)
  expect_true(is.na(reading_age(new_reading("i", "R"))))
})

test_that("mark far from any transect is rejected", {
  r <- example_reading()
  expect_identical(add_mark(r, 50, 80, max_offset = 10), r)
  expect_equal(nrow(add_mark_at_distance(r, "T1", 80)$marks), 4)
})

test_that("readings round-trip through JSON", {
  dir <- tempfile()
  r <- example_reading()
  r <- set_transect_label(r, "T1", "ventral")
  r$edge_type <- "opaque"
  r$readability <- 2L
  r$comments <- "nice"
  saved <- save_reading(r, dir)
  back <- load_reading(dir, "img.jpg", "R1")
  expect_equal(back$core, r$core)
  expect_equal(back$transects, r$transects)
  expect_equal(back$marks, r$marks)
  expect_equal(back$scale, r$scale)
  expect_equal(back$edge_type, "opaque")
  expect_equal(back$readability, 2L)
  expect_equal(back$fish_id, "F1")
  expect_false(is.na(back$created))
  expect_equal(increment_table(back), increment_table(r))

  empty <- new_reading("blank.jpg", "R1")
  save_reading(empty, dir)
  back <- load_reading(dir, "blank.jpg", "R1")
  expect_equal(back$marks, empty$marks)
  expect_length(back$transects, 0)
  expect_length(load_readings(dir), 2)
})

test_that("files from a newer schema are refused", {
  f <- tempfile(fileext = ".json")
  writeLines('{"schema_version": 99, "image": "a", "reader": "b"}', f)
  expect_error(read_reading_file(f), "newer version")
})
