# Twelve points on a circle of radius 1.2 around the origin
angle <- seq(0, 2 * pi, length.out = 13)[-13]
x <- 1.2 * cos(angle)
y <- 1.2 * sin(angle)
centre <- data.frame(x = 0, y = 0)

test_that("a ring of points around an empty disc gives the posterior", {
  res <- lmk_donut(x, y, r = 1, at = centre, theta0 = 0.85)
  expected <- data.frame(
    x = 0, y = 0, r = 1, n_in = 0, n_ring = 12, p = 1 - 0.85^13
  )
  expect_equal(res, expected)
})

test_that("the prior adds imagined points to the ring and to the disc", {
  res <- lmk_donut(x, y, r = 1, at = centre, theta0 = 0.85, prior = c(5, 5))
  expect_equal(res$p, stats::pbeta(0.85, 17, 5, lower.tail = FALSE))
})

test_that("points exactly at the two radii are in the disc and the ring", {
  res <- lmk_donut(c(1, 1), c(0, 1), r = 1, at = centre, theta0 = 0.85)
  expect_equal(res$n_in, 1)
  expect_equal(res$n_ring, 1)
})

test_that("an empty donut gives NA", {
  far <- data.frame(x = 10, y = 0)
  res <- lmk_donut(x, y, r = 1, at = far, theta0 = 0.85)
  expect_equal(res$n_in, 0)
  expect_equal(res$n_ring, 0)
  expect_equal(res$p, NA_real_)
})

test_that("the rows follow at and the donut follows r", {
  # From (5, 0) the distances are 2, sqrt(8) and 3. The posterior Beta(2, 2)
  # has the distribution function 3 * t^2 - 2 * t^3, which is 0.93925 at 0.85
  at <- data.frame(x = c(20, 5), y = c(0, 0))
  res <- lmk_donut(c(7, 7, 8), c(0, 2, 0), r = 2, at = at, theta0 = 0.85)
  expected <- data.frame(
    x = c(20, 5), y = c(0, 0), r = c(2, 2), n_in = c(0, 1), n_ring = c(0, 1),
    p = c(NA, 0.06075)
  )
  expect_equal(res, expected)
})

test_that("a wrong length of r, theta0 or prior gives an error", {
  expect_error(
    lmk_donut(x, y, r = c(1, 2), at = centre, theta0 = 0.85),
    "r must be a single radius"
  )
  expect_error(
    lmk_donut(x, y, r = 1, at = centre, theta0 = c(0.5, 0.85)),
    "theta0 must be a single number"
  )
  expect_error(
    lmk_donut(x, y, r = 1, at = centre, theta0 = 0.85, prior = 1),
    "prior must be two numbers"
  )
})
