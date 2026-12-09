#' Between-reader ageing precision
#'
#' Compares ages assigned to the same image by different readers. For each
#' image read by at least two readers it reports the average percent error
#' (APE; Beamish & Fournier 1981) and the coefficient of variation (CV;
#' Chang 1982), and whether all readers agreed.
#'
#' @param data A data frame with one row per reading, such as from
#'   [readings_table()].
#' @param id,reader,age Column names in `data`.
#' @return `age_precision()` returns one row per image with at least two
#'   non-missing ages. `precision_summary()` returns a one-row overview.
#' @examples
#' d <- data.frame(image = rep(c("a", "b"), each = 2),
#'                 reader = rep(c("R1", "R2"), 2),
#'                 age = c(3, 3, 5, 6))
#' age_precision(d)
#' precision_summary(age_precision(d))
#' @export
age_precision <- function(data, id = "image", reader = "reader", age = "age") {
  d <- data[!is.na(data[[age]]), , drop = FALSE]
  empty <- data.frame(image = character(), n_readers = integer(), ages = character(),
                      mean_age = numeric(), min_age = numeric(), max_age = numeric(),
                      ape = numeric(), cv = numeric(), agree = logical())
  if (nrow(d) == 0) return(empty)
  groups <- split(d, d[[id]])
  rows <- lapply(names(groups), function(g) {
    x <- groups[[g]][[age]]
    if (length(x) < 2) return(NULL)
    m <- mean(x)
    if (m == 0) {
      ape <- cv <- 0
    } else {
      ape <- 100 * mean(abs(x - m)) / m
      cv <- 100 * stats::sd(x) / m
    }
    data.frame(
      image = g,
      n_readers = length(x),
      ages = paste(paste0(groups[[g]][[reader]], ":", x), collapse = ", "),
      mean_age = m, min_age = min(x), max_age = max(x),
      ape = ape, cv = cv, agree = length(unique(x)) == 1,
      stringsAsFactors = FALSE
    )
  })
  rows <- Filter(Negate(is.null), rows)
  if (length(rows) == 0) return(empty)
  do.call(rbind, rows)
}

#' @rdname age_precision
#' @param precision Output of `age_precision()`.
#' @export
precision_summary <- function(precision) {
  n <- nrow(precision)
  within1 <- if (n) mean(precision$max_age - precision$min_age <= 1) else NA_real_
  data.frame(
    n_images = n,
    mean_ape = if (n) mean(precision$ape) else NA_real_,
    mean_cv = if (n) mean(precision$cv) else NA_real_,
    percent_agreement = if (n) 100 * mean(precision$agree) else NA_real_,
    percent_within_1 = 100 * within1
  )
}
