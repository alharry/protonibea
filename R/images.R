image_extensions <- c("jpg", "jpeg", "png", "gif", "bmp", "webp", "tif", "tiff")
browser_extensions <- c("jpg", "jpeg", "png", "gif", "bmp", "webp")

needs_magick <- function(what) {
  if (!requireNamespace("magick", quietly = TRUE)) {
    stop("The 'magick' package is needed ", what,
         ". Install it with install.packages(\"magick\").", call. = FALSE)
  }
}

needs_conversion <- function(file) {
  !tolower(tools::file_ext(file)) %in% browser_extensions
}

# Convert an image browsers cannot display (e.g. TIFF) to PNG in cache_dir.
# Returns the converted file's name within cache_dir.
convert_for_browser <- function(path, cache_dir) {
  needs_magick(paste("to display", tools::file_ext(path), "images"))
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  out_name <- paste0(sanitize_name(path), ".png")
  out <- file.path(cache_dir, out_name)
  if (!file.exists(out) || file.mtime(out) < file.mtime(path)) {
    # Apply any orientation tag, as read_image() does for profiles and
    # annotated images, so marks line up with what the reader saw.
    magick::image_write(read_image(path), out, format = "png")
  }
  out_name
}

read_image <- function(path) {
  needs_magick("to read images")
  img <- magick::image_read(path)[1]
  magick::image_orient(img)
}
