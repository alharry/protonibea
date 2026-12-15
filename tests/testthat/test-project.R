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

test_that("link_images links in bulk and relinking updates readings", {
  p <- open_project(example_project(tempfile()))
  r <- new_reading("F001_whole.jpg", "R1", fish_id = "F001", otolith = "left",
                   preparation = "whole")
  r$comments <- "x"
  save_reading(r, p$readings)

  link_images(p, data.frame(image = c("F002_section.jpg", "F003_whole.tif"),
                            fish_id = c("F002", "F003"), preparation = c("section", NA)))
  l <- read_links(p)
  expect_equal(l$fish_id[l$image == "F003_whole.tif"], "F003")
  expect_equal(l$preparation[l$image == "F003_whole.tif"], "whole")
  expect_error(link_images(p, data.frame(image = "a.jpg", fish_id = "nope")), "not in metadata")

  link_image(p, "F001_whole.jpg", "F004", "right", "whole")
  rr <- load_readings(p$readings)[[1]]
  expect_equal(rr$fish_id, "F004")
  expect_equal(rr$otolith, "right")
  expect_equal(rr$comments, "x")

  expect_error(unlink_image(p, "F001_whole.jpg"), "has 1 reading")
  unlink_image(p, "F002_section.jpg")
  expect_false("F002_section.jpg" %in% read_links(p)$image)
})

test_that("image_status flags unlinked, unknown fish and missing images", {
  p <- open_project(example_project(tempfile()))
  l <- read_links(p)
  l <- rbind(l, data.frame(image = "gone.jpg", fish_id = "F001", otolith = "left",
                           preparation = "whole", linked_by = NA, linked_at = NA))
  l$fish_id[l$image == "F001_section.jpg"] <- "F999"
  write_links(p, l)
  st <- image_status(p)
  s <- stats::setNames(st$status, st$image)
  expect_equal(unname(s[c("F001_whole.jpg", "F001_section.jpg", "F002_section.jpg", "gone.jpg")]),
               c("linked", "unknown fish", "not linked", "missing image"))
  expect_equal(st$image[1:2], c("F002_section.jpg", "F003_whole.tif")) # unlinked first
})

test_that("suggest_links matches whole fish IDs and keywords", {
  s <- suggest_links(c("F001_section.jpg", "F1_L_whole.tif", "F10-right.png", "x.jpg", "F1_F10.jpg"),
                     c("F001", "F1", "F10"))
  expect_equal(s$fish_id, c("F001", "F1", "F10", NA, "F10"))
  expect_equal(s$otolith, c("unknown", "left", "right", "unknown", "unknown"))
  expect_equal(s$preparation, c("section", "whole", "whole", "whole", "whole"))
  expect_match(s$note[4], "No fish")
})

test_that("fish_key_fields recognises different metadata column names", {
  std <- data.frame(fish_id = c("A", "B"), species = c("P. d", NA), length_mm = c(612, NA),
                    length_type = c("TL", NA), capture_date = c("2025-03-14", ""))
  k <- fish_key_fields(std)
  expect_equal(k$species, c("P. d", NA))
  expect_equal(k$length, c("612 mm TL", NA))
  expect_equal(k$date, c("2025-03-14", NA))

  alt <- data.frame(fish_id = c("X", "Y"), scientific_name = "Protonibea diacanthus",
                     date = c("2017-05-05", "2018-01-01"), FL = c(NA, 700), TL = c(824, 800))
  k <- fish_key_fields(alt)
  expect_equal(k$species, rep("Protonibea diacanthus", 2))
  expect_equal(k$length, c("824 mm TL", "800 mm TL"))
  expect_equal(k$date, c("2017-05-05", "2018-01-01"))
  expect_equal(unname(fish_choices(alt)), c("X", "Y"))
  expect_equal(names(fish_choices(alt))[1],
               "X · Protonibea diacanthus · 824 mm TL · 2017-05-05")
})

test_that("metadata files are checked, backed up and imported", {
  p <- open_project(example_project(tempfile()))
  new <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(fish_id = c("F001", "F005", ""), TL = c(600, 700, 1)), new,
                   row.names = FALSE)
  chk <- check_metadata_file(p, new)
  expect_equal(chk$n_fish, 2)
  expect_equal(chk$n_fish_before, 4)
  expect_equal(chk$n_no_id, 1)
  expect_equal(chk$orphaned_images, character()) # F001's images are still covered
  expect_equal(read_metadata(p)$fish_id, c("F001", "F002", "F003", "F004")) # unchanged

  link_image(p, "F002_section.jpg", "F002")
  expect_equal(check_metadata_file(p, new)$orphaned_images, "F002_section.jpg")

  res <- import_metadata(p, new)
  expect_true(file.exists(res$backup))
  expect_equal(nrow(utils::read.csv(res$backup)), 4)
  expect_equal(read_metadata(p)$fish_id, c("F001", "F005"))

  bad <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(id = 1), bad, row.names = FALSE)
  expect_error(check_metadata_file(p, bad), "fish_id")
  utils::write.csv(data.frame(fish_id = c("A", "A")), bad, row.names = FALSE)
  expect_error(import_metadata(p, bad), "Duplicate fish_id")
  expect_equal(read_metadata(p)$fish_id, c("F001", "F005")) # failed import changes nothing
  expect_error(import_metadata(p, p$metadata), "already")
})

test_that("open_project puts back missing project folders", {
  p <- create_project(file.path(tempfile(), "gone"))
  unlink(p$images, recursive = TRUE)
  q <- open_project(p$root)
  expect_true(dir.exists(q$images))
  expect_equal(attr(q, "restored"), "images")
  expect_length(attr(open_project(p$root), "restored"), 0)
})

test_that("suggest_links matches loosely written fish IDs", {
  ids <- c("BA240612-1", "BA240612-2", "BA240612-12", "BA240613-1", "BAR240613-1",
           "BA210928-1", "LC210928-1", "F1", "F10", "12")
  s <- suggest_links(c("BA24061201_2.tif", "BA2406121.jpg", "BAR240612-1.jpg",
                       "BA24061212_1.tif", "BA24061301_1.tif", "BAR24061301_1.tif",
                       "LC21092801.tif", "f01.jpg", "F10.jpg", "BA24061302_1.tif",
                       "x_12_left.jpg", "y_1_left.jpg"), ids)
  expect_equal(s$fish_id, c("BA240612-1", "BA240612-1", "BA240612-1", "BA240612-12",
                            "BA240613-1", "BAR240613-1", "LC210928-1", "F1", "F10",
                            NA, "12", NA))
  expect_match(s$note[1], "Close match")
  expect_equal(s$note[9], "")
})

test_that("suggest_links uses the default preparation when the name doesn't say", {
  s <- suggest_links(c("F1.tif", "F1_whole.tif", "F1_sect.tif"), "F1", preparation = "section")
  expect_equal(s$preparation, c("section", "whole", "section"))
  expect_equal(suggest_links("F1.tif", "F1")$preparation, "whole")
})

test_that("default preparation is kept in the project", {
  p <- create_project(file.path(tempfile(), "prep"))
  expect_equal(p$default_preparation, "whole")
  update_project_config(p, default_preparation = "section")
  expect_equal(open_project(p$root)$default_preparation, "section")
  expect_equal(jsonlite::fromJSON(file.path(p$root, "protonibea.json"))$name, "prep")
})
