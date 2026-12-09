#' Greyscale matrix of an image
#'
#' @param path Image file.
#' @return A numeric matrix of intensities from 0 (black) to 255 (white),
#'   with rows as image y and columns as image x.
#' @export
image_grey_matrix <- function(path) {
  img <- magick::image_convert(read_image(path), colorspace = "gray")
  a <- as.integer(magick::image_data(img, channels = "gray"))
  matrix(as.numeric(a[, , 1]), nrow = dim(a)[1], ncol = dim(a)[2])
}

bilinear <- function(m, x, y) {
  # Pixel i covers [i - 1, i); its centre is at i - 0.5.
  cx <- pmin(pmax(x + 0.5, 1), ncol(m))
  cy <- pmin(pmax(y + 0.5, 1), nrow(m))
  x0 <- pmin(floor(cx), ncol(m) - 1L); y0 <- pmin(floor(cy), nrow(m) - 1L)
  x0 <- pmax(x0, 1L); y0 <- pmax(y0, 1L)
  fx <- cx - x0; fy <- cy - y0
  x1 <- pmin(x0 + 1L, ncol(m)); y1 <- pmin(y0 + 1L, nrow(m))
  m[cbind(y0, x0)] * (1 - fx) * (1 - fy) + m[cbind(y0, x1)] * fx * (1 - fy) +
    m[cbind(y1, x0)] * (1 - fx) * fy + m[cbind(y1, x1)] * fx * fy
}

#' Intensity profile along a transect
#'
#' Samples image intensity at regular steps along a polyline. With
#' `width > 1`, intensity is averaged across a band perpendicular to the
#' transect, which reduces noise.
#'
#' @param m A greyscale matrix from [image_grey_matrix()].
#' @param points A polyline: data frame with `x` and `y`.
#' @param step Sampling interval in pixels.
#' @param width Band width in pixels.
#' @return A data frame with `distance_px`, `x`, `y` and `intensity`.
#' @export
transect_profile <- function(m, points, step = 1, width = 5) {
  cum <- polyline_cumlength(points)
  total <- cum[length(cum)]
  if (nrow(points) < 2 || total <= 0) {
    return(data.frame(distance_px = numeric(), x = numeric(), y = numeric(),
                      intensity = numeric()))
  }
  p <- polyline_points_at(points, seq(0, total, by = step))
  width <- max(1, round(width))
  offsets <- if (width > 1) seq(-(width - 1) / 2, (width - 1) / 2, length.out = width) else 0
  vals <- vapply(offsets, function(o) bilinear(m, p$x - o * p$dy, p$y + o * p$dx),
                 numeric(nrow(p)))
  vals <- matrix(vals, nrow = nrow(p))
  data.frame(distance_px = p$distance, x = p$x, y = p$y, intensity = rowMeans(vals))
}
