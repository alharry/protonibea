#' Create a double-click launcher for the app
#'
#' Writes a small file that starts protonibea in the web browser when
#' double-clicked, so readers don't need to open R or RStudio. On macOS this
#' is a `.command` file (it opens a Terminal window, which can be ignored); on
#' Windows a `.bat` file; on Linux a `.sh` script. Use the app's Quit button to
#' stop it.
#'
#' The launcher runs the copy of R that created it, so create it again after
#' upgrading R.
#'
#' @param dir Folder to write the launcher to; the Desktop by default.
#' @param project Optional project folder to open. If omitted, the app opens
#'   the project used last on that computer.
#' @param reader Optional reader ID to select at start-up.
#' @param port Optional fixed port, giving the app a stable address such as
#'   `http://127.0.0.1:7788` that can be bookmarked.
#' @param name File name for the launcher, without extension.
#' @param overwrite Replace an existing launcher of the same name?
#' @return The path to the launcher, invisibly.
#' @examples
#' \dontrun{
#' create_launcher()
#' create_launcher(project = "~/otoliths/black-jewfish-2026", reader = "R1")
#' }
#' @export
create_launcher <- function(dir = desktop_dir(), project = NULL, reader = NULL, port = NULL,
                            name = "protonibea", overwrite = FALSE) {
  if (!dir.exists(dir)) stop("Folder '", dir, "' does not exist.", call. = FALSE)
  if (!is.null(project)) {
    project <- normalizePath(path.expand(project), winslash = "/", mustWork = FALSE)
    if (!is_project(project)) {
      stop("'", project, "' is not a protonibea project.", call. = FALSE)
    }
  }
  if (!is.null(port)) port <- as.integer(port)

  os <- launcher_os()
  ext <- c(mac = ".command", windows = ".bat", unix = ".sh")[[os]]
  file <- file.path(dir, paste0(name, ext))
  if (file.exists(file) && !overwrite) {
    stop("'", file, "' already exists. Use overwrite = TRUE to replace it.", call. = FALSE)
  }

  writeLines(launcher_script(os, project = project, reader = reader, port = port), file)
  if (os != "windows") Sys.chmod(file, "755")
  message("Created ", file, "\nDouble-click it to start protonibea.")
  invisible(file)
}

launcher_os <- function() {
  if (.Platform$OS.type == "windows") "windows"
  else if (Sys.info()[["sysname"]] == "Darwin") "mac"
  else "unix"
}

desktop_dir <- function() {
  home <- if (.Platform$OS.type == "windows") Sys.getenv("USERPROFILE") else path.expand("~")
  # Windows with OneDrive backup keeps the Desktop inside OneDrive.
  roots <- c(if (.Platform$OS.type == "windows") Sys.getenv("OneDrive"), home)
  cands <- file.path(roots[nzchar(roots)], "Desktop")
  cands <- cands[dir.exists(cands)]
  if (length(cands)) cands[[1]] else home
}

# R code that the launcher runs.
launcher_call <- function(project = NULL, reader = NULL, port = NULL, quote = "'") {
  str <- function(x) {
    x <- gsub("\\", "\\\\", x, fixed = TRUE)
    paste0(quote, gsub(quote, paste0("\\", quote), x, fixed = TRUE), quote)
  }
  args <- c(
    if (!is.null(project)) paste0("project = ", str(project)),
    if (!is.null(reader)) paste0("reader = ", str(reader)),
    if (!is.null(port)) paste0("port = ", port, "L")
  )
  paste0("protonibea::run_app(", paste(args, collapse = ", "), ")")
}

launcher_script <- function(os, project = NULL, reader = NULL, port = NULL,
                            rscript = file.path(R.home("bin"), "Rscript")) {
  if (os == "windows") {
    # cmd.exe: the -e argument is double-quoted, so the R code uses single quotes.
    code <- launcher_call(project, reader, port, quote = "'")
    rscript <- gsub("/", "\\", paste0(rscript, ".exe"), fixed = TRUE)
    c("@echo off",
      "title protonibea",
      "echo Starting protonibea in your web browser. Use Quit in the app to stop it.",
      sprintf("\"%s\" -e \"%s\"", rscript, code),
      "if errorlevel 1 pause")
  } else {
    # sh: the -e argument is single-quoted, so the R code uses double quotes.
    code <- launcher_call(project, reader, port, quote = "\"")
    code <- gsub("'", "'\\''", code, fixed = TRUE)
    c("#!/bin/bash",
      "echo 'Starting protonibea in your web browser. Use Quit in the app to stop it.'",
      sprintf("'%s' -e '%s' || { echo; echo 'protonibea stopped with an error (see above).'; read -r -p 'Press Enter to close.' _; }",
              gsub("'", "'\\''", rscript, fixed = TRUE), code))
  }
}
