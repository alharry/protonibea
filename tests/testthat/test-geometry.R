test_that("projection onto a polyline gives distance along it", {
  p <- data.frame(x = c(0, 10, 10), y = c(0, 0, 10))
  expect_equal(polyline_cumlength(p), c(0, 10, 20))
  pr <- project_to_polyline(p, 12, 5)
  expect_equal(pr$distance, 15)
  expect_equal(c(pr$x, pr$y), c(10, 5))
  expect_equal(pr$offset, 2)
  # Beyond the end clamps to the last vertex
  expect_equal(project_to_polyline(p, 10, 30)$distance, 20)
})

test_that("points at distances interpolate along segments", {
  p <- data.frame(x = c(0, 10, 10), y = c(0, 0, 10))
  q <- polyline_points_at(p, c(0, 5, 10, 15, 25))
  expect_equal(q$x, c(0, 5, 10, 10, 10))
  expect_equal(q$y, c(0, 0, 0, 5, 10))
  expect_equal(q$dy[4], 1)
})
