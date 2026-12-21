test_that("images can be flagged for retaking, changed and unflagged", {
  p <- create_project(file.path(tempfile(), "flags"))
  expect_equal(nrow(read_image_flags(p)), 0)
  expect_named(retake_list(p), c("image", "fish_id", "otolith", "preparation", "reason",
                                 "note", "flagged_by", "flagged_at"))

  flag_image(p, "b.jpg", "Out of focus", "retake\nat 2x", "AH")
  flag_image(p, "a.jpg", "Poor lighting")
  d <- read_image_flags(p)
  expect_equal(d$image, c("a.jpg", "b.jpg"))
  expect_equal(d$note, c("", "retake at 2x"))
  expect_equal(d$flagged_by, c(NA, "AH"))

  # Flagging again replaces the earlier flag.
  flag_image(p, "b.jpg", "Glare or bubbles", "", "JS")
  d <- read_image_flags(p)
  expect_equal(nrow(d), 2)
  expect_equal(d$reason[d$image == "b.jpg"], "Glare or bubbles")

  expect_error(flag_image(p, "a.jpg", "Bad fish"), "reason must be one of")

  unflag_image(p, "a.jpg")
  expect_equal(read_image_flags(p)$image, "b.jpg")
  expect_false(file.exists(paste0(p$flags, ".tmp")))
})

test_that("the retake list adds each image's fish", {
  p <- create_project(file.path(tempfile(), "retake"))
  write.csv(data.frame(fish_id = "F1"), p$metadata, row.names = FALSE)
  link_images(p, data.frame(image = "F1.jpg", fish_id = "F1", otolith = "left",
                            preparation = "section"))
  flag_image(p, "F1.jpg", "Cropped or incomplete")
  flag_image(p, "loose.jpg", "Other", "not linked")
  r <- retake_list(p)
  expect_equal(r$fish_id, c("F1", NA))
  expect_equal(r$otolith, c("left", NA))
  expect_equal(r$reason, c("Cropped or incomplete", "Other"))
})

test_that("flags are not part of the exports", {
  p <- create_project(file.path(tempfile(), "noexport"))
  flag_image(p, "x.jpg", "Out of focus")
  files <- export_project(p, annotated_images = FALSE, profiles = FALSE)
  expect_false(any(grepl("flag|retake", files)))
})
