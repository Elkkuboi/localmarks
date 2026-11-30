test_that("the example gives the hand computed table", {
  res <- lmk_indices(
    example_points, example_nb(),
    total = "ba", value = "h", class = "species"
  )
  expected <- data.frame(
    x = c(1, 5.5),
    y = c(0, 0),
    r = c(1.5, 1.5),
    n = c(3, 2),
    intensity = c(0.4244, 0.2829),
    covered = c(1, 1),
    ba_per_area = c(0.0127, 0.0057),
    h_mean = c(20, 15),
    h_sd = c(10, 4.2426),
    h_max = c(30, 18),
    h_gini = c(0.2222, 0.1),
    h_bowley = c(NA_real_, NA_real_),
    species_gini_simpson = c(0.6667, 0)
  )
  expect_equal(round(res, 4), expected)
})

test_that("stats chooses the statistics of a value column", {
  res <- lmk_indices(
    example_points, example_nb(),
    value = "h", stats = c("mean", "max")
  )
  expect_equal(
    names(res),
    c("x", "y", "r", "n", "intensity", "covered", "h_mean", "h_max")
  )
})

test_that("stats can be a named list of own functions", {
  res <- lmk_indices(
    example_points, example_nb(),
    value = "h", stats = list(range = function(v, w) max(v) - min(v))
  )
  expect_equal(res$h_range, c(20, 6))
})

test_that("mingling is computed when the points are the reference points", {
  nb <- lmk_neighbourhoods(example_points$x, example_points$y, r = 1.5)
  res <- lmk_indices(example_points, nb, class = "species")
  expect_equal(res$species_mingling, c(0, 0.5, 1, 0, 0))
})

test_that("the conditional Gini compares each point with its neighbours", {
  nb <- lmk_neighbourhoods(example_points$x, example_points$y, r = 1.5)
  res <- lmk_indices(example_points, nb, value = "h")
  expect_equal(res$h_gini_conditional, c(1 / 6, 1 / 6, 0.1, 0.1, 0.1))
})

test_that("the conditional Gini is NA without other neighbours", {
  nb <- lmk_neighbourhoods(example_points$x, example_points$y, r = 0.5)
  res <- lmk_indices(example_points, nb, value = "h")
  expect_equal(res$h_gini_conditional, rep(NA_real_, 5))
})

test_that("per multiplies the densities", {
  one <- lmk_indices(example_points, example_nb(), total = "ba")
  ten <- lmk_indices(example_points, example_nb(), total = "ba", per = 10)
  expect_equal(ten$intensity, 10 * one$intensity)
  expect_equal(ten$ba_per_area, 10 * one$ba_per_area)
})

test_that("a missing column gives an error", {
  expect_error(
    lmk_indices(example_points, example_nb(), value = "height"),
    "Columns not found in points: height"
  )
})
