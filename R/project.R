# Project folders ---------------------------------------------------------------

metadata_template <- c("fish_id", "species", "length_mm", "length_type", "sex",
                       "capture_date", "location")
links_columns <- c("image", "fish_id", "otolith", "preparation", "linked_by", "linked_at")
otolith_choices <- c("left", "right", "unknown")
preparation_choices <- c("whole", "section", "other")

#' Create a protonibea project folder
#'
#' Creates the folder structure described in `DESIGN.md`, with template
#' `metadata.csv`, `readers.csv` and `image_links.csv` files. Existing files
#' are never overwritten.
#'
#' @param path Folder to create (or to add the structure to).
#' @param name Project name.
#' @return The project (see [open_project()]), invisibly.
#' @export
create_project <- function(path, name = basename(normalizePath(path, mustWork = FALSE))) {
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  for (d in c("images", "readings", "measurements", "exports")) {
    dir.create(file.path(path, d), showWarnings = FALSE)
  }
  write_if_missing <- function(df, file) {
    f <- file.path(path, file)
    if (!file.exists(f)) utils::write.csv(df, f, row.names = FALSE, na = "")
  }
  empty_df <- function(cols) {
    stats::setNames(as.data.frame(rep(list(character()), length(cols))), cols)
  }
  write_if_missing(empty_df(metadata_template), "metadata.csv")
  write_if_missing(empty_df(c("reader_id", "name")), "readers.csv")
  write_if_missing(empty_df(links_columns), "image_links.csv")
  cfg <- file.path(path, "protonibea.json")
  if (!file.exists(cfg)) {
    writeLines(jsonlite::toJSON(list(
      name = name,
      schema_version = SCHEMA_VERSION,
      created = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
    ), auto_unbox = TRUE, pretty = TRUE), cfg)
  }
  invisible(open_project(path))
}

#' Is a folder a protonibea project?
#' @param path A folder.
#' @export
is_project <- function(path) {
  is.character(path) && length(path) == 1 && nzchar(path) &&
    file.exists(file.path(path, "protonibea.json"))
}

#' Open a protonibea project
#'
#' @param path Project folder.
#' The images can be in the project's own `images/` folder or in a folder
#' elsewhere (see [set_images_folder()]); the app only reads them.
#'
#' @param path Project folder.
#' @return A project: a list of paths (`root`, `images`, `readings`,
#'   `exports`, `metadata`, `readers`, `links`, `flags`), the project `name`,
#'   its `species` ID (`NA` if not set; see [set_project_species()]),
#'   `images_external` (`TRUE` if the images are outside the project) and
#'   `images_found` (`FALSE` if that folder can't be found on this computer).
#' @export
open_project <- function(path) {
  if (!is_project(path)) {
    stop("'", path, "' is not a protonibea project (no protonibea.json). ",
         "Use create_project() to set one up.", call. = FALSE)
  }
  root <- normalizePath(path)
  cfg <- jsonlite::fromJSON(file.path(root, "protonibea.json"))
  # Put back any of the project's folders that have been deleted or moved,
  # so the app and exports always have somewhere to look and write.
  images <- resolve_images_folder(root, cfg$images_folder)
  restored <- character()
  for (d in c(if (!images$external) "images", "readings")) {
    if (!dir.exists(file.path(root, d)) && dir.create(file.path(root, d))) {
      restored <- c(restored, d)
    }
  }
  # Projects made before the Measure tab have no measurements folder yet.
  dir.create(file.path(root, "measurements"), showWarnings = FALSE)
  structure(list(
    root = root,
    name = cfg$name %||% basename(root),
    images = images$path,
    images_external = images$external,
    images_found = dir.exists(images$path),
    readings = file.path(root, "readings"),
    measurements = file.path(root, "measurements"),
    exports = file.path(root, "exports"),
    metadata = file.path(root, "metadata.csv"),
    readers = file.path(root, "readers.csv"),
    links = file.path(root, "image_links.csv"),
    flags = file.path(root, "image_flags.csv"),
    default_preparation = cfg$default_preparation %||% "whole",
    species = cfg$species %||% NA_character_
  ), class = "protonibea_project", restored = restored)
}

#' @export
print.protonibea_project <- function(x, ...) {
  cat("<protonibea project> ", x$name, "\n  ", x$root, "\n", sep = "")
  invisible(x)
}

read_csv_chr <- function(path, cols = NULL) {
  if (!file.exists(path)) {
    df <- data.frame()
  } else {
    df <- utils::read.csv(path, colClasses = "character", check.names = FALSE,
                          na.strings = c("", "NA"), strip.white = TRUE)
  }
  for (c in setdiff(cols, names(df))) df[[c]] <- if (nrow(df)) NA_character_ else character()
  df
}

#' Fish metadata
#'
#' Reads `metadata.csv`. `fish_id` must be present and unique; `length_mm`
#' is converted to numbers. All other columns are kept as text.
#'
#' @param project A project from [open_project()].
#' @return A data frame with one row per fish.
#' @export
read_metadata <- function(project) {
  clean_metadata(read_csv_chr(project$metadata), "metadata.csv")
}

# Checks shared by read_metadata() and check_metadata_file(): a fish_id column
# with unique values. Rows without a fish_id are dropped.
clean_metadata <- function(md, what) {
  if (!"fish_id" %in% names(md)) {
    stop(what, " must have a 'fish_id' column.", call. = FALSE)
  }
  md <- md[!is.na(md$fish_id) & nzchar(md$fish_id), , drop = FALSE]
  dup <- unique(md$fish_id[duplicated(md$fish_id)])
  if (length(dup)) {
    stop("Duplicate fish_id in ", what, ": ", paste(utils::head(dup, 10), collapse = ", "),
         if (length(dup) > 10) ", ...", call. = FALSE)
  }
  if ("length_mm" %in% names(md)) md$length_mm <- suppressWarnings(as.numeric(md$length_mm))
  rownames(md) <- NULL
  md
}

#' Import a metadata file into a project
#'
#' `check_metadata_file()` reads a CSV and reports what importing it would
#' do, without changing anything: it fails if the file has no `fish_id`
#' column or duplicate fish IDs, and lists linked images whose fish is not in
#' the new file. `import_metadata()` runs the same checks, backs up the
#' project's current `metadata.csv` to `metadata_backups/`, and replaces it
#' with the file.
#'
#' @param project A project from [open_project()].
#' @param file Path to a CSV file with one row per fish and a `fish_id`
#'   column, such as an export from a database.
#' @return A list with `file`, `n_fish`, `n_fish_before`, `n_no_id` (rows
#'   without a fish_id, which are ignored), `columns`, `orphaned_images`
#'   (linked images whose fish is missing from the file) and, from
#'   `import_metadata()`, `backup` (path of the backup, or `NULL`).
#' @export
check_metadata_file <- function(project, file) {
  if (!file.exists(file)) stop("File not found: ", file, call. = FALSE)
  if (!tolower(tools::file_ext(file)) %in% c("csv", "txt")) {
    stop("Choose a CSV file.", call. = FALSE)
  }
  raw <- tryCatch(read_csv_chr(file), error = function(e) {
    stop("Could not read ", basename(file), " as a CSV file: ", conditionMessage(e), call. = FALSE)
  })
  md <- clean_metadata(raw, basename(file))
  if (!nrow(md)) stop(basename(file), " has no fish with a fish_id.", call. = FALSE)
  before <- tryCatch(nrow(read_metadata(project)), error = function(e) NA_integer_)
  links <- read_links(project)
  list(
    file = normalizePath(file, winslash = "/"),
    n_fish = nrow(md),
    n_fish_before = before,
    n_no_id = nrow(raw) - nrow(md),
    columns = names(md),
    orphaned_images = links$image[!links$fish_id %in% md$fish_id]
  )
}

#' @rdname check_metadata_file
#' @export
import_metadata <- function(project, file) {
  chk <- check_metadata_file(project, file)
  if (normalizePath(project$metadata, winslash = "/", mustWork = FALSE) == chk$file) {
    stop("That is already the project's metadata.csv.", call. = FALSE)
  }
  chk$backup <- NULL
  if (file.exists(project$metadata) && file.size(project$metadata) > 0) {
    dir <- file.path(project$root, "metadata_backups")
    dir.create(dir, showWarnings = FALSE)
    chk$backup <- file.path(dir, paste0("metadata-", format(Sys.time(), "%Y%m%d-%H%M%S"), ".csv"))
    if (!file.copy(project$metadata, chk$backup)) {
      stop("Could not back up the current metadata.csv; nothing was changed.", call. = FALSE)
    }
  }
  tmp <- paste0(project$metadata, ".tmp")
  if (!file.copy(file, tmp, overwrite = TRUE) || !file.rename(tmp, project$metadata)) {
    stop("Could not write metadata.csv.", call. = FALSE)
  }
  invisible(chk)
}

#' Readers
#'
#' @param project A project from [open_project()].
#' @param reader_id Short reader identifier, e.g. initials.
#' @param name Reader's full name.
#' @return `read_readers()` returns a data frame; `add_reader()` returns the
#'   updated data frame invisibly.
#' @export
read_readers <- function(project) {
  r <- read_csv_chr(project$readers, c("reader_id", "name"))
  r[!is.na(r$reader_id) & nzchar(r$reader_id), , drop = FALSE]
}

#' @rdname read_readers
#' @export
add_reader <- function(project, reader_id, name = "") {
  reader_id <- trimws(reader_id)
  if (!grepl("^[A-Za-z0-9_-]+$", reader_id)) {
    stop("Reader ID may contain only letters, numbers, '-' and '_'.", call. = FALSE)
  }
  r <- read_readers(project)
  if (tolower(reader_id) %in% tolower(r$reader_id)) {
    stop("Reader '", reader_id, "' already exists.", call. = FALSE)
  }
  r <- rbind(r[, c("reader_id", "name")], data.frame(reader_id = reader_id, name = name))
  utils::write.csv(r, project$readers, row.names = FALSE, na = "")
  invisible(r)
}

#' Images in a project
#'
#' @param project A project from [open_project()].
#' @return Image paths relative to the project's `images` folder.
#' @export
project_images <- function(project) {
  files <- list.files(project$images, recursive = TRUE)
  ext <- tolower(tools::file_ext(files))
  sort(files[ext %in% image_extensions])
}

#' Link images to fish
#'
#' Each image must be linked to a fish in the metadata before it is read.
#'
#' @param project A project from [open_project()].
#' @param image Image path relative to the `images` folder.
#' @param fish_id A `fish_id` from the metadata.
#' @param otolith `"left"`, `"right"` or `"unknown"`.
#' @param preparation `"whole"`, `"section"` or `"other"`.
#' @param linked_by Who made the link.
#' @return `read_links()` returns the links table; `link_image()` returns the
#'   updated table invisibly.
#' @export
read_links <- function(project) {
  l <- read_csv_chr(project$links, links_columns)
  l[!is.na(l$image), links_columns, drop = FALSE]
}

#' @rdname read_links
#' @export
link_image <- function(project, image, fish_id, otolith = "unknown",
                       preparation = "whole", linked_by = NA_character_) {
  link_images(project, data.frame(image = image, fish_id = fish_id, otolith = otolith,
                                  preparation = preparation, stringsAsFactors = FALSE),
              linked_by = linked_by)
}

#' Link several images to fish at once
#'
#' Every fish must be in the metadata. Existing links for these images are
#' replaced, and any readings of a relinked image are updated to the new fish,
#' otolith and preparation.
#'
#' @param project A project from [open_project()].
#' @param links A data frame with columns `image`, `fish_id`, and optionally
#'   `otolith` and `preparation`.
#' @param linked_by Who made the links.
#' @return The updated links table, invisibly.
#' @export
link_images <- function(project, links, linked_by = NA_character_) {
  links <- as.data.frame(links, stringsAsFactors = FALSE)
  if (!nrow(links)) return(invisible(read_links(project)))
  links$otolith <- links$otolith %||% "unknown"
  links$preparation <- links$preparation %||% "whole"
  links$otolith[is.na(links$otolith) | !nzchar(links$otolith)] <- "unknown"
  links$preparation[is.na(links$preparation) | !nzchar(links$preparation)] <- "whole"

  md <- read_metadata(project)
  bad <- setdiff(links$fish_id, md$fish_id)
  if (length(bad)) {
    stop("Fish not in metadata.csv: ", paste0("'", bad, "'", collapse = ", "), ".",
         call. = FALSE)
  }
  bad <- c(setdiff(links$otolith, otolith_choices), setdiff(links$preparation, preparation_choices))
  if (length(bad)) stop("Unknown otolith or preparation: ", paste(bad, collapse = ", "), call. = FALSE)
  if (anyDuplicated(links$image)) stop("Each image can be linked only once.", call. = FALSE)

  new <- data.frame(
    image = links$image, fish_id = links$fish_id, otolith = links$otolith,
    preparation = links$preparation, linked_by = linked_by,
    linked_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), stringsAsFactors = FALSE
  )
  l <- read_links(project)
  l <- rbind(l[!l$image %in% new$image, , drop = FALSE], new)
  write_links(project, l)
  update_reading_links(project, new)
  invisible(read_links(project))
}

#' @rdname read_links
#' @export
unlink_image <- function(project, image) {
  n <- sum(vapply(load_readings(project$readings), function(r) identical(r$image, image),
                  logical(1)))
  if (n > 0) {
    stop("'", image, "' has ", n, " reading(s), so it can't be unlinked. ",
         "Link it to the correct fish instead.", call. = FALSE)
  }
  l <- read_links(project)
  write_links(project, l[l$image != image, , drop = FALSE])
  invisible(read_links(project))
}

write_links <- function(project, l) {
  l <- l[order(l$image), links_columns, drop = FALSE]
  tmp <- paste0(project$links, ".tmp")
  utils::write.csv(l, tmp, row.names = FALSE, na = "")
  file.rename(tmp, project$links)
}

# Keep readings in step with their image's link.
update_reading_links <- function(project, links) {
  for (r in load_readings(project$readings)) {
    i <- match(r$image, links$image)
    if (is.na(i)) next
    if (identical(r$fish_id, links$fish_id[i]) && identical(r$otolith, links$otolith[i]) &&
        identical(r$preparation, links$preparation[i])) next
    r$fish_id <- links$fish_id[i]
    r$otolith <- links$otolith[i]
    r$preparation <- links$preparation[i]
    save_reading(r, project$readings)
  }
}

#' Suggest image links from file names
#'
#' Looks for a `fish_id` from the metadata in each image's file name (or
#' folder), and for `left`/`right`/`L`/`R` and
#' `whole`/`section`/`sect`/`sec`/`ts`.
#'
#' Fish IDs are matched loosely, because images are often named a little
#' differently from the metadata: separators and leading zeros in numbers are
#' ignored, so `BA24061201_2`, `BA240612-01` and `BA2406121` all match fish
#' `BA240612-1`; and a letter prefix matches when one starts with the other
#' (`BAR240612-1` matches `BA240612-1`, but `LC240612-1` does not). IDs that
#' are short numbers (fewer than four digits) must match exactly. A number
#' must end where the fish's number ends, so `F1` never matches `F10`. An
#' exact match beats a loose one, and an exact prefix beats a shorter or
#' longer one; if several fish still match equally well none is suggested and
#' the note lists them.
#'
#' @param images Image paths.
#' @param fish_ids Fish IDs from the metadata.
#' @param preparation Preparation to suggest when the file name does not say.
#' @return A data frame with `image`, suggested `fish_id` (`NA` if none),
#'   `otolith`, `preparation`, and `note` explaining problems or loose
#'   matches.
#' @export
suggest_links <- function(images, fish_ids, preparation = c("whole", "section")) {
  preparation <- match.arg(preparation)
  fish_ids <- unique(fish_ids[!is.na(fish_ids) & nzchar(fish_ids)])
  if (!length(images)) {
    return(data.frame(image = character(), fish_id = character(), otolith = character(),
                      preparation = character(), note = character()))
  }
  names <- tools::file_path_sans_ext(basename(images))
  full <- tolower(paste(dirname(images), names))
  score <- fish_match_scores(full, fish_ids)

  out <- lapply(seq_along(images), function(k) {
    sc <- score[k, ]
    best <- if (length(sc)) max(sc) else 0
    hits <- if (best > 0) fish_ids[sc == best] else character()
    # Several exact matches (F1_F10): the longest ID wins, as F1 is part of F10.
    if (best == 4) hits <- hits[nchar(hits) == max(nchar(hits))]
    fish <- if (length(hits) == 1) hits else NA_character_
    note <- if (length(hits) > 1) paste("Several fish match:", paste(hits, collapse = ", "))
            else if (!length(hits)) "No fish ID found in the name"
            else if (best < 4) "Close match; check the fish" else ""
    tokens <- strsplit(full[k], "[^a-z0-9]+")[[1]]
    otolith <- if (any(tokens %in% c("left", "l", "lt", "lft"))) "left"
               else if (any(tokens %in% c("right", "r", "rt", "rgt"))) "right" else "unknown"
    prep <- if (any(grepl("^(section|sectioned|sect|sec|ts)$", tokens))) "section"
            else if (any(tokens %in% c("whole", "wh", "w"))) "whole" else preparation
    data.frame(image = images[k], fish_id = fish, otolith = otolith, preparation = prep,
               note = note, stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

# How well each fish ID matches each (lower-case) name: a matrix with one row
# per name and one column per fish. 4 = the ID appears exactly as a whole
# word; 3 = a loose match with the same letter prefix; 2 = a loose match with
# a longer or shorter prefix (BA/BAR); 0 = no match.
fish_match_scores <- function(names, fish_ids) {
  sc <- matrix(0, nrow = length(names), ncol = length(fish_ids))
  for (j in seq_along(fish_ids)) {
    id <- tolower(fish_ids[j])
    exact <- grepl(paste0("(^|[^a-z0-9])", regex_escape(id), "($|[^a-z0-9])"), names)
    rx <- loose_id_regex(id)
    loose <- if (is.null(rx)) integer(length(names)) else {
      m <- regexpr(rx$pattern, names, perl = TRUE)
      if (!rx$letters_first) ifelse(m > 0, 3L, 0L) else {
        st <- attr(m, "capture.start")[, 1]
        ln <- attr(m, "capture.length")[, 1]
        got <- ifelse(m > 0, substr(names, st, st + ln - 1), NA_character_)
        ifelse(is.na(got), 0L, ifelse(got == rx$letters, 3L, 2L))
      }
    }
    sc[, j] <- ifelse(exact, 4L, loose)
  }
  sc
}

# A regular expression matching a fish ID written loosely: any one separator
# (or none) between its parts, extra leading zeros on numbers, and a leading
# letter prefix that may be longer or shorter (BA/BAR). NULL (exact matching
# only) when the ID has no letters or digits, or is a short number.
loose_id_regex <- function(id) {
  tok <- regmatches(id, gregexpr("[a-z]+|[0-9]+", id))[[1]]
  if (!length(tok)) return(NULL)
  is_num <- grepl("^[0-9]", tok)
  part <- ifelse(is_num, paste0("0*", sub("^0+(?=.)", "", tok, perl = TRUE)), tok)
  letters_first <- !is_num[1]
  if (letters_first) {
    L <- tok[1]
    # A shortened prefix keeps at least two letters (BAR -> BA, not B).
    shorter <- if (nchar(L) > 2) substring(L, 1, 2:(nchar(L) - 1)) else character()
    part[1] <- paste0("(", paste(c(paste0(L, "[a-z]*"), rev(shorter)), collapse = "|"), ")")
  } else if (sum(nchar(tok[is_num])) < 4) {
    return(NULL) # short numbers like "12" would match too much; exact only
  }
  pattern <- paste0(
    if (letters_first) "(?<![a-z0-9])" else "(?<![0-9])",
    paste(part, collapse = "[^a-z0-9]?"),
    if (is_num[length(tok)]) "(?![0-9])" else "(?![a-z])"
  )
  list(pattern = pattern, letters_first = letters_first, letters = if (letters_first) tok[1])
}

# Change settings stored in the project's protonibea.json.
update_project_config <- function(project, ...) {
  path <- file.path(project$root, "protonibea.json")
  cfg <- utils::modifyList(jsonlite::fromJSON(path, simplifyVector = FALSE), list(...))
  tmp <- paste0(path, ".tmp")
  writeLines(jsonlite::toJSON(cfg, auto_unbox = TRUE, pretty = TRUE, null = "null"), tmp)
  file.rename(tmp, path)
  invisible(cfg)
}

regex_escape <- function(x) gsub("([][{}()+*^$|\\\\?.\\\\])", "\\\\\\1", x)

#' Link status of every image
#'
#' @param project A project from [open_project()].
#' @param images,links,metadata,readings Project contents; read from the
#'   project by default.
#' @return A data frame with one row per image file or link: `image`,
#'   `status` (`"linked"`, `"not linked"`, `"unknown fish"` or
#'   `"missing image"`), `fish_id`, `otolith`, `preparation`, `n_readings`.
#' @export
image_status <- function(project, images = project_images(project), links = read_links(project),
                         metadata = read_metadata(project),
                         readings = load_readings(project$readings)) {
  all <- union(images, links$image)
  lk <- links[match(all, links$image), , drop = FALSE]
  read_images <- vapply(readings, function(r) r$image %||% NA_character_, character(1))
  status <- ifelse(!all %in% images, "missing image",
            ifelse(is.na(lk$fish_id), "not linked",
            ifelse(!lk$fish_id %in% metadata$fish_id, "unknown fish", "linked")))
  out <- data.frame(
    image = all, status = status, fish_id = lk$fish_id, otolith = lk$otolith,
    preparation = lk$preparation,
    n_readings = vapply(all, function(i) sum(read_images == i), integer(1), USE.NAMES = FALSE),
    stringsAsFactors = FALSE
  )
  out[order(out$status != "not linked", out$image), , drop = FALSE]
}

image_link <- function(links, image) {
  l <- links[links$image == image, , drop = FALSE]
  if (nrow(l) == 0) NULL else as.list(l[1, ])
}

#' Example project
#'
#' Copies a small example project with synthetic otolith images to a new
#' folder, so you can try the app without touching real data.
#'
#' @param path Where to put the copy. Defaults to a temporary folder.
#' @return The path to the example project.
#' @examples
#' \dontrun{
#' run_app(example_project())
#' }
#' @export
example_project <- function(path = file.path(tempdir(), "protonibea-example")) {
  src <- system.file("extdata", "example_project", package = "protonibea")
  if (!nzchar(src)) stop("Example project not found.", call. = FALSE)
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  file.copy(list.files(src, full.names = TRUE, all.files = FALSE), path, recursive = TRUE)
  create_project(path)
  path
}

#' Overview of a project's progress and data problems
#'
#' Counts fish, images, links and readings, summarises progress by reader and
#' by fish, and lists problems worth fixing: images not linked to a fish,
#' links to missing images or to fish not in the metadata, fish with no
#' images, and readings whose image is missing.
#'
#' @param project A project from [open_project()].
#' @param readings Readings to summarise; by default all readings in the
#'   project.
#' @return A list with `counts` (named integers), `readers` and `fish` (data
#'   frames) and `checks` (a named list of character vectors).
#' @export
project_overview <- function(project, readings = load_readings(project$readings)) {
  md <- tryCatch(read_metadata(project), error = function(e) NULL)
  links <- read_links(project)
  images <- project_images(project)
  readers <- read_readers(project)
  rs <- readings_table(readings)
  linked <- intersect(images, links$image)

  reader_ids <- union(readers$reader_id, rs$reader)
  by_reader <- data.frame(
    reader = reader_ids,
    name = readers$name[match(reader_ids, readers$reader_id)],
    images_read = vapply(reader_ids, function(r) length(unique(rs$image[rs$reader == r])),
                         integer(1)),
    aged = vapply(reader_ids, function(r) sum(rs$reader == r & !is.na(rs$age)), integer(1)),
    stringsAsFactors = FALSE, row.names = NULL
  )
  by_reader$percent_of_linked <- if (length(linked)) {
    round(100 * by_reader$images_read / length(linked))
  } else rep(NA_real_, nrow(by_reader))

  fish <- if (is.null(md)) data.frame(fish_id = character()) else md
  lk <- links[links$image %in% images, , drop = FALSE]
  fish$n_images <- vapply(fish$fish_id, function(f) sum(lk$fish_id == f), integer(1))
  fish$n_readings <- vapply(fish$fish_id, function(f) sum(rs$fish_id %in% f), integer(1))

  list(
    counts = c(
      fish = nrow(fish), images = length(images), linked = length(linked),
      readings = nrow(rs), readers = nrow(readers)
    ),
    readers = by_reader,
    fish = fish,
    checks = list(
      unlinked_images = setdiff(images, links$image),
      links_missing_image = setdiff(links$image, images),
      links_unknown_fish = if (is.null(md)) character() else
        unique(links$image[!links$fish_id %in% md$fish_id]),
      fish_without_images = setdiff(fish$fish_id, lk$fish_id),
      readings_missing_image = unique(setdiff(rs$image, images))
    )
  )
}

#' Key details of each fish, whatever the metadata columns are called
#'
#' Finds the species, length and capture date in metadata that may use
#' different column names: species from `species`, `scientific_name`,
#' `species_long`, `common_name` or `common`; length from `length_mm` (with
#' `length_type`) or else `TL`, `FL` or `SL` (in mm); date from
#' `capture_date`, `date` or `start_date`.
#'
#' @param md Metadata, as from [read_metadata()].
#' @return A data frame with character columns `species`, `length` (e.g.
#'   `"824 mm TL"`) and `date`, one row per row of `md`; `NA` where unknown.
#' @export
fish_key_fields <- function(md) {
  n <- nrow(md)
  ok <- function(x) !is.na(x) & nzchar(trimws(as.character(x)))
  first_of <- function(cols) {
    out <- rep(NA_character_, n)
    for (col in intersect(cols, names(md))) {
      v <- as.character(md[[col]])
      out <- ifelse(is.na(out) & ok(v), v, out)
    }
    out
  }
  len <- rep(NA_character_, n)
  if ("length_mm" %in% names(md)) {
    type <- if ("length_type" %in% names(md)) md$length_type else NA
    len <- ifelse(ok(md$length_mm),
                  paste0(md$length_mm, " mm", ifelse(ok(type), paste0(" ", type), "")), NA)
  }
  for (col in intersect(c("TL", "FL", "SL"), names(md))) {
    len <- ifelse(is.na(len) & ok(md[[col]]), paste(md[[col]], "mm", col), len)
  }
  data.frame(
    species = first_of(c("species", "scientific_name", "species_long", "common_name", "common")),
    length = len,
    date = substr(first_of(c("capture_date", "date", "start_date")), 1, 10),
    stringsAsFactors = FALSE
  )
}
