# Per-computer settings: last project and reader. Stored outside projects so
# that each person's choices stay on their own computer.

settings_path <- function() {
  dir <- getOption("protonibea.settings_dir", tools::R_user_dir("protonibea", "config"))
  file.path(dir, "settings.json")
}

read_settings <- function() {
  path <- settings_path()
  if (!file.exists(path)) return(list())
  tryCatch(jsonlite::fromJSON(path, simplifyVector = FALSE), error = function(e) list())
}

write_settings <- function(...) {
  s <- utils::modifyList(read_settings(), list(...))
  path <- settings_path()
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tryCatch(
    writeLines(jsonlite::toJSON(s, auto_unbox = TRUE, pretty = TRUE, null = "null"), path),
    error = function(e) NULL
  )
  invisible(s)
}

computer_user <- function() {
  u <- Sys.info()[["user"]]
  if (is.null(u) || !nzchar(u)) NA_character_ else u
}
