# Polyline geometry. A polyline is a data frame with columns x and y.

#' Cumulative distance along a polyline
#'
#' @param p A data frame with columns `x` and `y`.
#' @return Numeric vector, the distance from the first vertex to each vertex.
#' @export
polyline_cumlength <- function(p) {
  if (nrow(p) == 0) return(numeric())
  c(0, cumsum(sqrt(diff(p$x)^2 + diff(p$y)^2)))
}

#' Project a point onto a polyline
#'
#' Finds the nearest point on the polyline.
#'
#' @inheritParams polyline_cumlength
#' @param x,y The point.
#' @return A list with `distance` (along the polyline from its first vertex),
#'   `x`, `y` (the nearest point) and `offset` (distance from the point to
#'   the polyline).
#' @export
project_to_polyline <- function(p, x, y) {
  n <- nrow(p)
  if (n == 0) return(NULL)
  if (n == 1) {
    return(list(distance = 0, x = p$x, y = p$y, offset = sqrt((x - p$x)^2 + (y - p$y)^2)))
  }
  cum <- polyline_cumlength(p)
  best <- NULL
  for (i in seq_len(n - 1)) {
    ax <- p$x[i]; ay <- p$y[i]
    bx <- p$x[i + 1]; by <- p$y[i + 1]
    abx <- bx - ax; aby <- by - ay
    len2 <- abx^2 + aby^2
    t <- if (len2 == 0) 0 else max(0, min(1, ((x - ax) * abx + (y - ay) * aby) / len2))
    qx <- ax + t * abx; qy <- ay + t * aby
    d <- sqrt((x - qx)^2 + (y - qy)^2)
    if (is.null(best) || d < best$offset) {
      best <- list(distance = cum[i] + t * sqrt(len2), x = qx, y = qy, offset = d)
    }
  }
  best
}

#' Points at given distances along a polyline
#'
#' @inheritParams polyline_cumlength
#' @param s Distances along the polyline (clamped to its length).
#' @return A data frame with `distance`, `x`, `y`, and `dx`, `dy` (unit
#'   direction of the segment at that point).
#' @export
polyline_points_at <- function(p, s) {
  cum <- polyline_cumlength(p)
  total <- cum[length(cum)]
  s <- pmin(pmax(s, 0), total)
  if (nrow(p) < 2 || total == 0) {
    return(data.frame(distance = s, x = rep(p$x[1], length(s)), y = rep(p$y[1], length(s)),
                      dx = 1, dy = 0))
  }
  i <- findInterval(s, cum, rightmost.closed = TRUE, all.inside = TRUE)
  seg <- cum[i + 1] - cum[i]
  t <- ifelse(seg > 0, (s - cum[i]) / seg, 0)
  segx <- p$x[i + 1] - p$x[i]
  segy <- p$y[i + 1] - p$y[i]
  len <- sqrt(segx^2 + segy^2)
  len[len == 0] <- 1
  data.frame(distance = s, x = p$x[i] + t * segx, y = p$y[i] + t * segy,
             dx = segx / len, dy = segy / len)
}
