# Keep per-computer settings out of the user's real config during tests.
options(protonibea.settings_dir = file.path(tempdir(), "pn-settings"))

# A reading with core at (0, 0), straight transect to (100, 0), annuli at 30
# and 60, a check at 45, and a scale bar of 50 px = 1 mm.
example_reading <- function() {
  r <- new_reading("img.jpg", "R1", fish_id = "F1", otolith = "left", preparation = "section")
  r <- add_scale_point(r, 0, 200)
  r <- add_scale_point(r, 50, 200)
  r <- set_core(r, 0, 0)
  r <- new_transect(r)
  r <- add_transect_point(r, "T1", 100, 0)
  r <- add_mark(r, 60, 3)
  r <- add_mark(r, 30, -2)
  r <- add_mark(r, 45, 1, type = "check")
  r
}

tmp_project <- function() {
  path <- tempfile("pn-project-")
  create_project(path)
}
