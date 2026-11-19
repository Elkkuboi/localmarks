test_that("sums are taken over the neighbours of each reference point", {
  nb <- example_nb()
  expect_equal(sum_by_point(nb, rep(1, 5)), c(3, 2))
  expect_equal(sum_by_point(nb, example_points$ba), c(0.09, 0.04))
})

test_that("statistics are taken over the neighbours of each reference point", {
  nb <- example_nb()
  expect_equal(stat_by_point(nb, example_points$h, lmk_stat_mean), c(20, 15))
})

test_that("a missing value is left out of a statistic", {
  h <- example_points$h
  h[3] <- NA
  expect_equal(stat_by_point(example_nb(), h, lmk_stat_mean), c(15, 15))
})

test_that("an empty neighbourhood gives sum 0 and statistic NA", {
  nb <- example_nb()
  nb$at <- rbind(nb$at, data.frame(x = 100, y = 0))
  nb$area <- rep(pi * 1.5^2, 3)
  expect_equal(sum_by_point(nb, example_points$ba), c(0.09, 0.04, 0))
  expect_equal(
    stat_by_point(nb, example_points$h, lmk_stat_mean),
    c(20, 15, NA)
  )
})
