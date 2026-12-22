new_dir <- function() {
  d <- tempfile("pn-species-")
  dir.create(d)
  d
}

test_that("species IDs come from scientific names", {
  expect_equal(species_id("Lates calcarifer"), "lates_calcarifer")
  expect_equal(species_id("  Polydactylus  macrochir "), "polydactylus_macrochir")
})

test_that("the built-in species are listed", {
  lib <- species_library(folder = NULL)
  expect_setequal(lib$id, c("lates_calcarifer", "polydactylus_macrochir",
                            "eleutheronema_tetradactylum"))
  expect_true(all(lib$source == "built-in"))
  s <- read_species("lates_calcarifer", folder = NULL)
  expect_equal(s$common_name, "Barramundi")
  expect_equal(s$preparation, "section")
  expect_equal(s$measurement_types$id,
               c("ventral_radius", "alternative_axis", "otolith_weight"))
  expect_equal(reference_type(s$measurement_types)$id, "ventral_radius")
  expect_null(read_species("no_such_fish", folder = NULL))
  expect_null(read_species(NA, folder = NULL))
})

test_that("species saved to the shared folder replace built-in ones", {
  folder <- new_dir()
  expect_error(write_species(read_species("lates_calcarifer", NULL), folder = NULL),
               "shared species folder")
  s <- read_species("lates_calcarifer", folder = folder)
  s$notes <- "Our notes"
  s$other_names <- "barra"
  s$measurement_types <- s$measurement_types[s$measurement_types$id != "otolith_weight", ]
  out <- write_species(s, folder = folder)
  expect_equal(out$source, "shared")
  expect_equal(out$other_names, "barra")

  lib <- species_library(folder = folder)
  expect_equal(nrow(lib), 3)
  expect_true(lib$edited[lib$id == "lates_calcarifer"])
  back <- read_species("lates_calcarifer", folder = folder)
  expect_equal(back$notes, "Our notes")
  expect_false("otolith_weight" %in% back$measurement_types$id)

  expect_true(remove_shared_species("lates_calcarifer", folder = folder))
  expect_equal(read_species("lates_calcarifer", folder = folder)$source, "built-in")
})

test_that("new species start from a starter list or another species", {
  folder <- new_dir()
  s <- new_species("Protonibea diacanthus", "Black jewfish", preparation = "whole")
  expect_equal(s$id, "protonibea_diacanthus")
  expect_equal(reference_type(s$measurement_types)$id, "posterior_radius")
  write_species(s, folder = folder)
  expect_true("protonibea_diacanthus" %in% species_library(folder = folder)$id)

  copy <- new_species("Lutjanus sebae", from = read_species("lates_calcarifer", NULL))
  expect_equal(copy$common_name, "Lutjanus sebae")
  expect_equal(copy$preparation, "section")
  expect_equal(copy$axis_notes, "")
  expect_true("alternative_axis" %in% copy$measurement_types$id)
  expect_error(new_species(" "), "scientific name")
})

test_that("a project's species is guessed from its metadata", {
  lib <- species_library(folder = NULL)
  md <- data.frame(fish_id = 1:3, scientific_name = c("Lates calcarifer", "lates  calcarifer", NA))
  expect_equal(guess_species(md, lib), "lates_calcarifer")
  md <- data.frame(fish_id = 1:2, species = c("Bluenose salmon", "Barramundi"),
                   common_name = c("bluenose  salmon", "x"))
  expect_equal(guess_species(md, lib), "eleutheronema_tetradactylum")
  expect_true(is.na(guess_species(data.frame(fish_id = 1, species = "Cod"), lib)))
  expect_true(is.na(guess_species(data.frame(fish_id = 1), lib)))
})

test_that("a project records its species", {
  root <- file.path(new_dir(), "p")
  p <- create_project(root, name = "p")
  expect_true(is.na(p$species))
  p <- set_project_species(p, "lates_calcarifer")
  expect_equal(open_project(root)$species, "lates_calcarifer")
  set_project_species(p, NA)
  expect_true(is.na(open_project(root)$species))
})

test_that("measurement lists are compared ignoring order and wording", {
  a <- starter_measurement_types("sectioned")
  b <- a[rev(seq_len(nrow(a))), ]
  b$description <- "different"
  expect_true(same_measurement_types(a, b))
  expect_false(same_measurement_types(a, b, wording = TRUE))
  expect_true(same_measurement_types(a, a[rev(seq_len(nrow(a))), ], wording = TRUE))
  b$required[b$id == "dorsal_radius"] <- TRUE
  expect_false(same_measurement_types(a, b))
  expect_false(same_measurement_types(a, NULL))
})

test_that("bluenose salmon defaults to whole otoliths with a posterodorsal reference", {
  s <- read_species("eleutheronema_tetradactylum", folder = NULL)
  expect_equal(s$preparation, "whole")
  expect_equal(s$measurement_types$id, c("posterodorsal_radius", "measurement_axis"))
  expect_equal(reference_type(s$measurement_types)$id, "posterodorsal_radius")
})

test_that("barramundi has an example image", {
  ex <- species_examples(read_species("lates_calcarifer", folder = NULL))
  expect_equal(nrow(ex), 1)
  expect_true(file.exists(ex$path))
})

test_that("example images are found, and travel with edited copies", {
  s <- read_species("eleutheronema_tetradactylum", folder = NULL)
  ex <- species_examples(s)
  expect_equal(nrow(ex), 1)
  expect_true(file.exists(ex$path))
  expect_match(ex$caption, "reference axis")

  folder <- new_dir()
  saved <- write_species(s, folder = folder)
  expect_equal(saved$examples$file, "examples/whole_proximal.jpg")
  expect_true(file.exists(file.path(folder, s$id, "examples", "whole_proximal.jpg")))
  expect_true(startsWith(species_examples(saved)$path, folder))

  # A shared copy saved before the built-in species had images uses the built-in ones.
  old <- new_dir()
  s0 <- s
  s0$examples <- s0$examples[0, ]
  s0 <- write_species(s0, folder = old)
  expect_false(file.exists(file.path(old, s$id, "examples")))
  ex0 <- species_examples(read_species(s$id, folder = old))
  expect_equal(nrow(ex0), 1)
  expect_true(file.exists(ex0$path))

  # Species without examples, and examples whose file is missing.
  expect_equal(nrow(species_examples(read_species("polydactylus_macrochir", folder = NULL))), 0)
  s$examples <- data.frame(file = "nope.jpg", caption = "")
  s$path <- folder
  expect_equal(nrow(species_examples(s)), 0)
  # A new species copied from bluenose doesn't take its images.
  expect_equal(nrow(new_species("Eleutheronema rhadinum", from = s)$examples), 0)
})
