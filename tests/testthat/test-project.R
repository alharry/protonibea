test_that("create_project makes the folder structure", {
  p <- tmp_project()
  expect_true(is_project(p$root))
  for (d in c("images", "readings", "exports")) expect_true(dir.exists(file.path(p$root, d)))
  expect_equal(nrow(read_metadata(p)), 0)
  expect_equal(nrow(read_readers(p)), 0)
  expect_equal(nrow(read_links(p)), 0)
  expect_error(open_project(tempdir()), "not a protonibea project")
})

test_that("metadata must have unique fish IDs", {
  p <- tmp_project()
  write.csv(data.frame(fish_id = c("A", "A")), p$metadata, row.names = FALSE)
  expect_error(read_metadata(p), "Duplicate")
})

test_that("readers can be added once", {
  p <- tmp_project()
  add_reader(p, "AH", "A Harry")
  expect_equal(read_readers(p)$reader_id, "AH")
  expect_error(add_reader(p, "ah"), "already exists")
  expect_error(add_reader(p, "A H"), "only letters")
})

test_that("images can only be linked to fish in the metadata", {
  p <- tmp_project()
  write.csv(data.frame(fish_id = c("F1", "F2"), length_mm = c(100, 200)), p$metadata,
            row.names = FALSE)
  expect_error(link_image(p, "a.jpg", "F9"), "not in metadata")
  link_image(p, "a.jpg", "F1", "left", "section")
  link_image(p, "a.jpg", "F2", "right", "whole") # re-linking replaces
  l <- read_links(p)
  expect_equal(nrow(l), 1)
  expect_equal(l$fish_id, "F2")
  expect_equal(image_link(l, "a.jpg")$otolith, "right")
  expect_null(image_link(l, "b.jpg"))
})

test_that("example project opens with images, fish and links", {
  path <- example_project(tempfile())
  p <- open_project(path)
  expect_setequal(project_images(p), c("F001_section.jpg", "F001_whole.jpg",
                                       "F002_section.jpg", "F003_whole.tif"))
  expect_equal(nrow(read_metadata(p)), 4)
  expect_equal(nrow(read_links(p)), 2)
})

test_that("project_overview counts progress and finds problems", {
  path <- example_project(tempfile())
  p <- open_project(path)
  r <- new_reading("F001_whole.jpg", "R1", fish_id = "F001")
  r <- set_core(r, 10, 10)
  save_reading(r, p$readings)
  ghost <- new_reading("gone.jpg", "R2", fish_id = "F002")
  ghost$comments <- "x"
  save_reading(ghost, p$readings)

  ov <- project_overview(p)
  expect_equal(unname(ov$counts[c("fish", "images", "linked", "readings", "readers")]),
               c(4, 4, 2, 2, 2))
  expect_equal(ov$readers$images_read[ov$readers$reader == "R1"], 1)
  expect_equal(ov$readers$percent_of_linked[ov$readers$reader == "R1"], 50)
  expect_equal(ov$fish$n_images[ov$fish$fish_id == "F001"], 2)
  expect_equal(ov$fish$n_readings[ov$fish$fish_id == "F001"], 1)
  expect_setequal(ov$checks$unlinked_images, c("F002_section.jpg", "F003_whole.tif"))
  expect_setequal(ov$checks$fish_without_images, c("F002", "F003", "F004"))
  expect_equal(ov$checks$readings_missing_image, "gone.jpg")
  expect_length(ov$checks$links_missing_image, 0)
})

test_that("project_overview works on a new, empty project", {
  p <- create_project(file.path(tempfile(), "empty"))
  ov <- project_overview(p)
  expect_equal(unname(ov$counts), c(0, 0, 0, 0, 0))
  expect_equal(nrow(ov$readers), 0)
  expect_equal(nrow(ov$fish), 0)
})
