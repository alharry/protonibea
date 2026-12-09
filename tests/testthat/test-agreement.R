test_that("APE and CV match hand calculations", {
  d <- data.frame(image = rep(c("a", "b", "c"), each = 2), reader = rep(c("R1", "R2"), 3),
                  age = c(3, 3, 4, 6, 0, 0))
  p <- age_precision(d)
  expect_equal(p$ape[p$image == "b"], 100 * mean(abs(c(4, 6) - 5)) / 5)
  expect_equal(p$cv[p$image == "b"], 100 * sd(c(4, 6)) / 5)
  expect_equal(p$ape[p$image == "a"], 0)
  expect_equal(p$ape[p$image == "c"], 0)
  s <- precision_summary(p)
  expect_equal(s$n_images, 3)
  expect_equal(s$percent_agreement, 200 / 3)
})
