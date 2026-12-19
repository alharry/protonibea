fake_batch <- function(n = 12, ppm = rep(100, n), radius = NULL, otolith = "left",
                       fish = sprintf("F%d", seq_len(n))) {
  ms <- list()
  for (i in seq_len(n)) {
    m <- new_measurement(sprintf("i%02d.jpg", i), fish_id = fish[i],
                         otolith = rep_len(otolith, n)[i], preparation = "section")
    m <- add_scale_point(m, 0, 0)
    m <- add_scale_point(m, ppm[i], 0)
    m <- set_scale_length(m, 1)
    m <- measure_core(m, 0, 0)
    r <- if (is.null(radius)) 0.01 * (300 + 20 * i) else radius[i]
    m <- measure_point(m, "ventral_radius", "radius", 0, ppm[i] * r)
    ms[[m$image]] <- m
  }
  ms
}

test_that("plot data joins measurements to fish details", {
  ty <- starter_measurement_types("sectioned")
  ms <- fake_batch(4)
  md <- data.frame(fish_id = sprintf("F%d", 1:4), FL = c("320", "340", "", "380"),
                   sex = c("M", "F", "M", "F"), site = c("a", "a", "a", "a"))
  links <- data.frame(image = "i01.jpg", fish_id = "F4", otolith = "right",
                      preparation = "section")
  d <- measurement_plot_data(ms, ty, links, md)
  expect_equal(nrow(d), 4)
  expect_equal(d$fish_id[1], "F4")
  expect_equal(d$otolith[1], "right")
  expect_type(d$FL, "double")
  expect_true(is.na(d$FL[3]))
  expect_equal(d$ventral_radius[2], 3.4)
  expect_equal(attr(d, "fish_cols"), "FL")
  expect_true("sex" %in% attr(d, "group_cols"))
  expect_false("site" %in% attr(d, "group_cols"))
  expect_equal(nrow(measurement_plot_data(list(), ty)), 0)
})

test_that("fit_measurement fits a line and flags points outside the band", {
  set.seed(1)
  x <- seq(300, 800, length.out = 40)
  y <- 0.005 * x + stats::rnorm(40, 0, 0.05)
  y[10] <- y[10] + 1
  f <- fit_measurement(x, y)
  expect_true(f$ok)
  expect_equal(f$n, 40)
  expect_true(f$outside[10])
  expect_lt(sum(f$outside), 5)
  expect_equal(f$coef[2], 0.005, tolerance = 0.1)
  expect_true(all(f$line$lwr <= f$line$fit & f$line$fit <= f$line$upr))
  # Power curve on log scales.
  w <- 1e-4 * x^0.8
  fl <- fit_measurement(x, w, log = TRUE)
  expect_equal(fl$coef[2], 0.8, tolerance = 1e-6)
  expect_false(fit_measurement(1:4, 1:4)$ok)
  expect_true(is.na(fit_measurement(c(1:6, NA), c(1:6, 1))$outside[7]))
})

test_that("calibration unlike every other image is flagged", {
  expect_equal(scale_check(c(100, 101, 99, 130)), c(FALSE, FALSE, FALSE, TRUE))
  # Two magnifications are both fine.
  expect_false(any(scale_check(c(100, 101, 50, 50.5))))
  expect_equal(scale_check(c(100, NA, 150)), c(FALSE, NA, FALSE))
})

test_that("measurement checks find calibration and left/right problems", {
  ty <- starter_measurement_types("sectioned")
  ms <- fake_batch(6, ppm = c(100, 100, 100, 100, 100, 140),
                   radius = c(3, 3.5, 4, 4.5, 3, 3.1),
                   otolith = c("left", "left", "left", "left", "right", "right"),
                   fish = c("F1", "F2", "F3", "F4", "F1", "F2"))
  d <- measurement_plot_data(ms, ty)
  ck <- measurement_checks(d, ty)
  expect_true("i06.jpg" %in% ck$image[ck$check == "Unusual calibration"])
  lr <- ck[ck$check == "Left and right differ", ]
  expect_setequal(lr$image, c("i02.jpg", "i06.jpg"))
  expect_equal(nrow(measurement_checks(d[0, ], ty)), 0)
})
