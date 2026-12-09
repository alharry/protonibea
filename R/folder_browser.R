# Helpers for the in-app folder browser (used to open and create projects).
# The app runs on the user's own computer, so the server's file system is
# their file system.

# Sub-folders of `path`, hidden ones excluded, with whether each is a
# protonibea project.
list_subdirs <- function(path, max = 500) {
  dirs <- tryCatch(list.dirs(path, recursive = FALSE, full.names = TRUE),
                   error = function(e) character())
  dirs <- dirs[!startsWith(basename(dirs), ".")]
  dirs <- dirs[order(tolower(basename(dirs)))]
  if (length(dirs) > max) dirs <- dirs[seq_len(max)]
  data.frame(
    name = basename(dirs),
    path = dirs,
    is_project = vapply(dirs, is_project, logical(1), USE.NAMES = FALSE),
    stringsAsFactors = FALSE
  )
}

# Common starting places: home, Desktop, Documents and cloud-synced folders
# such as OneDrive.
quick_locations <- function() {
  home <- normalizePath("~", winslash = "/", mustWork = FALSE)
  out <- c(Home = home, Desktop = file.path(home, "Desktop"),
           Documents = file.path(home, "Documents"))
  cloud <- c(
    list.dirs(file.path(home, "Library", "CloudStorage"), recursive = FALSE), # macOS
    Sys.glob(file.path(home, "OneDrive*"))                                    # Windows
  )
  if (length(cloud)) {
    lab <- sub("^OneDrive-", "OneDrive \u2013 ", basename(cloud))
    lab <- ifelse(nchar(lab) > 32, paste0(substr(lab, 1, 31), "\u2026"), lab)
    out <- c(out, stats::setNames(cloud, lab))
  }
  out <- out[dir.exists(out)]
  out[!duplicated(out)]
}

# A folder-name for a new project: no path separators or characters that are
# awkward in folder names.
valid_project_name <- function(name) {
  nzchar(name) && !grepl("[/\\\\:*?\"<>|]", name) && !name %in% c(".", "..")
}
