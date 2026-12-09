test_that("launcher_call builds a parseable run_app call with escaped strings", {
  expect_equal(launcher_call(), "protonibea::run_app()")
  code <- launcher_call(project = "C:\\it's here", reader = "R1", port = 7788, quote = "'")
  ex <- parse(text = code)[[1]]
  expect_equal(ex$project, "C:\\it's here")
  expect_equal(ex$reader, "R1")
  expect_identical(ex$port, 7788L)
  ex2 <- parse(text = launcher_call(project = 'a "b"', quote = "\""))[[1]]
  expect_equal(ex2$project, 'a "b"')
})

test_that("unix launcher script passes the R code through the shell intact", {
  skip_on_os("windows")
  dir <- tempfile(); dir.create(dir)
  proj <- create_project(file.path(dir, "it's a project"))
  script <- launcher_script("unix", project = proj$root, reader = "R1")
  # Replace Rscript with a stand-in that prints its -e argument.
  echo <- file.path(dir, "echo-args"); writeLines(c("#!/bin/sh", 'printf "%s" "$2"'), echo)
  Sys.chmod(echo, "755")
  script <- sub(file.path(R.home("bin"), "Rscript"), echo, script, fixed = TRUE)
  f <- file.path(dir, "l.sh"); writeLines(script, f)
  out <- system2("bash", f, stdout = TRUE)
  ex <- parse(text = out[length(out)])[[1]]
  expect_equal(ex$project, proj$root)
  expect_equal(ex$reader, "R1")
})

test_that("create_launcher writes an executable file and refuses to overwrite", {
  dir <- tempfile(); dir.create(dir)
  f <- suppressMessages(create_launcher(dir, name = "pn"))
  expect_true(file.exists(f))
  if (.Platform$OS.type != "windows") {
    expect_true(file.access(f, 1) == 0)
  }
  expect_error(create_launcher(dir, name = "pn"), "already exists")
  expect_silent(suppressMessages(create_launcher(dir, name = "pn", overwrite = TRUE)))
  expect_error(create_launcher(dir, project = dir), "not a protonibea project")
})

test_that("windows launcher quotes paths for cmd.exe", {
  s <- launcher_script("windows", project = "C:/Users/me/proj", rscript = "C:/R/bin/Rscript")
  expect_match(s[4], '^"C:\\\\R\\\\bin\\\\Rscript.exe" -e "protonibea::run_app\\(project = \'C:/Users/me/proj\'\\)"$')
})
