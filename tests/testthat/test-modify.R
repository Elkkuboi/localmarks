test_that("a constant weight halves n and keeps the other indices", {
  nb <- example_nb()
  half <- lmk_set_weights(nb, function(d) 0.5)
  res <- lmk_indices(
    example_points, nb,
    total = "ba", value = "h", class = "species"
  )
  res_half <- lmk_indices(
    example_points, half,
    total = "ba", value = "h", class = "species"
  )
  others <- setdiff(names(res), "n")
  expect_equal(res_half$n, c(1.5, 1))
  expect_equal(res_half[others], res[others])
})

test_that("a Gaussian kernel gives the hand computed area", {
  nb <- lmk_neighbourhoods(
    example_points$x, example_points$y,
    r = 20, at = example_at
  )
  gauss <- lmk_set_weights(nb, function(d) exp(-d^2 / (2 * 10^2)))
  expect_equal(round(gauss$area, 1), c(543.3, 543.3))
})

test_that("only the neighbours in the same zone are kept", {
  nb <- lmk_neighbourhoods(example_points$x, example_points$y, r = 1.5)
  cut <- lmk_cut_by_zone(nb, zone = c("a", "a", "b", "b", "b"))
  expect_equal(cut$pairs$to[cut$pairs$from == 2], c(1, 2))
})
