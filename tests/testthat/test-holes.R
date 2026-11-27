test_that("a hole point gets the smallest radius where p is above prob", {
  # Three reference points at the radii 2 and 1. The first two have the same
  # x but not the same y. The first one is a hole point at both radii, the
  # second one only at 2 and the third one at neither. The radii come from
  # the rows 4 and 2, so the second reference point is first in the result
  donut <- data.frame(
    x = c(0, 0, 20, 0, 0, 20), y = c(0, 10, 0, 0, 10, 0),
    r = c(2, 2, 2, 1, 1, 1), n_in = 0, n_ring = c(5, 5, 5, 5, 5, 0),
    p = c(0.95, 0.9, 0.8, 0.9, 0.5, NA)
  )
  res <- lmk_holes(donut, prob = 0.8)
  expected <- data.frame(x = 0, y = c(10, 0), r = c(2, 1), hole = c(1, 2))
  expect_equal(res, expected)
})

test_that("hole points at most the radii plus gap apart are in one hole", {
  # The distances are 3 and 5, and the sums of the radii are 3 and 4. With
  # gap = 1 the first and the last point are joined only through the middle one
  donut <- data.frame(
    x = c(0, 3, 8), y = 0, r = c(1, 2, 2), n_in = 0, n_ring = 5, p = 0.9
  )
  expect_equal(lmk_holes(donut, prob = 0.8)$hole, c(1, 1, 2))
  expect_equal(lmk_holes(donut, prob = 0.8, gap = 1)$hole, c(1, 1, 1))
})

test_that("a pair exactly at the limit is joined with decimals too", {
  # The distance 0.8 - 0.1 is a little more than 0.7 in floating point
  donut <- data.frame(
    x = c(0.1, 0.8), y = 0, r = 0.35, n_in = 0, n_ring = 5, p = 0.9
  )
  expect_equal(lmk_holes(donut, prob = 0.8)$hole, c(1, 1))
})

test_that("drop removes the hole points near an empty donut", {
  # The hole points are at x = 1 and x = 5. The donut at x = 0 is empty at
  # the largest radius 2, and the donut at x = 6 only at the radius 1. At the
  # radius 2 the donut at x = 5 has points only in the disc and the donut at
  # x = 6 only in the ring
  donut <- data.frame(
    x = rep(c(0, 1, 5, 6), 2), y = 0, r = rep(c(1, 2), each = 4),
    n_in = c(0, 0, 0, 0, 0, 2, 2, 0), n_ring = c(0, 5, 5, 0, 0, 5, 0, 2),
    p = c(NA, 0.9, 0.9, NA, NA, 0.5, 0.1, 0.5)
  )
  expect_equal(lmk_holes(donut, prob = 0.8)$x, c(1, 5))
  res <- lmk_holes(donut, prob = 0.8, drop = 1)
  expected <- data.frame(x = 5, y = 0, r = 1, hole = 1)
  expect_equal(res, expected)
})

test_that("no hole points gives the table without rows", {
  donut <- data.frame(
    x = c(0, 5), y = 0, r = 1, n_in = 3, n_ring = 3, p = 0.2
  )
  res <- lmk_holes(donut, prob = 0.8)
  expected <- data.frame(
    x = numeric(0), y = numeric(0), r = numeric(0), hole = numeric(0)
  )
  expect_equal(res, expected)
})
