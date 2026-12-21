make_images <- function(dir, files = c("a.jpg", "batch2/b.tif", "notes.txt")) {
  for (f in files) {
    dir.create(dirname(file.path(dir, f)), recursive = TRUE, showWarnings = FALSE)
    file.create(file.path(dir, f))
  }
  normalizePath(dir, winslash = "/")
}

test_that("projects use their own images/ folder by default", {
  p <- create_project(file.path(tempfile(), "own"))
  expect_false(p$images_external)
  expect_true(p$images_found)
  expect_equal(normalizePath(p$images), normalizePath(file.path(p$root, "images")))
})

test_that("a project can point at images kept elsewhere", {
  top <- tempfile("pn-top-")
  p <- create_project(file.path(top, "projects", "barra"))
  photos <- make_images(file.path(top, "photos", "barra"))
  p <- set_images_folder(p, photos)
  expect_true(p$images_external)
  expect_equal(p$images, photos)
  expect_equal(project_images(p), c("a.jpg", "batch2/b.tif"))
  # Stored relative to the project, so it survives moving both together.
  expect_equal(images_folder_setting(p)$shared, "../../photos/barra")
  moved <- tempfile("pn-moved-")
  dir.create(moved)
  file.copy(file.path(top, c("projects", "photos")), moved, recursive = TRUE)
  p2 <- open_project(file.path(moved, "projects", "barra"))
  expect_true(p2$images_found)
  expect_equal(project_images(p2), c("a.jpg", "batch2/b.tif"))

  # Back to the project's own folder.
  p <- set_images_folder(p, NULL)
  expect_false(p$images_external)
  expect_true(is.na(images_folder_setting(p)$shared))
  # Choosing the project's own images/ is the same as the default.
  p <- set_images_folder(p, file.path(p$root, "images"))
  expect_true(is.na(images_folder_setting(p)$shared))
  expect_error(set_images_folder(p, file.path(top, "nope")), "not a folder")
})

test_that("a missing images folder is reported, not recreated", {
  top <- tempfile("pn-top-")
  p <- create_project(file.path(top, "proj"))
  photos <- make_images(file.path(top, "photos"))
  p <- set_images_folder(p, photos)
  unlink(photos, recursive = TRUE)
  p <- open_project(p$root)
  expect_false(p$images_found)
  expect_equal(p$images, photos)
  expect_false(dir.exists(photos))
  expect_length(project_images(p), 0)
  expect_length(attr(p, "restored"), 0)
})

test_that("a computer can use its own path to the images", {
  top <- tempfile("pn-top-")
  p <- create_project(file.path(top, "proj"))
  shared <- make_images(file.path(top, "shared"))
  here <- make_images(file.path(top, "here"), "c.png")
  p <- set_images_folder(p, shared)
  p <- set_images_folder(p, here, this_computer = TRUE)
  expect_equal(p$images, here)
  expect_equal(project_images(p), "c.png")
  st <- images_folder_setting(p)
  expect_equal(st$shared, "../shared")
  expect_equal(st$this_computer, here)
  expect_error(set_images_folder(p, NULL, this_computer = TRUE), "Choose a folder")
  # Setting the shared folder again clears this computer's own path.
  p <- set_images_folder(p, shared)
  expect_true(is.na(images_folder_setting(p)$this_computer))
  expect_equal(p$images, shared)
})

test_that("relative paths are used only when the folders share a parent", {
  expect_equal(relative_to("/Users/me/od/photos/x", "/Users/me/od/proj/p"), "../../photos/x")
  expect_equal(relative_to("/Users/me/p/pics", "/Users/me/p"), "pics")
  expect_equal(relative_to("/Volumes/share/x", "/Users/me/p"), "/Volumes/share/x")
  expect_equal(relative_to("/Users/you/x", "/Users/me/p"), "/Users/you/x")
})

test_that("folder_images lists images in sub-folders and gives up on huge trees", {
  d <- make_images(tempfile("pn-imgs-"))
  expect_equal(folder_images(d), c("a.jpg", "batch2/b.tif"))
  expect_null(folder_images(d, max_dirs = 1))
})

test_that("collapse_dots tidies paths that don't exist", {
  expect_equal(collapse_dots("/a/b/../c/./d"), "/a/c/d")
  expect_equal(collapse_dots("C:/x/y/../../z"), "C:/z")
})
