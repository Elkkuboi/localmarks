test_that("equal weights give the same as base R", {
  h <- example_points$h
  w <- rep(1, 5)
  probs <- c(0.25, 0.5, 0.75)
  expect_equal(lmk_stat_mean(h, w), mean(h))
  expect_equal(lmk_stat_sd(h, w), stats::sd(h))
  expect_equal(
    weighted_quantile(h, w, probs),
    stats::quantile(h, probs, names = FALSE)
  )
})

test_that("a constant weight gives the same as weight one", {
  h <- example_points$h
  species <- example_points$species
  one <- rep(1, 5)
  half <- rep(0.5, 5)
  expect_equal(lmk_stat_mean(h, half), lmk_stat_mean(h, one))
  expect_equal(lmk_stat_sd(h, half), lmk_stat_sd(h, one))
  expect_equal(lmk_stat_max(h, half), lmk_stat_max(h, one))
  expect_equal(lmk_stat_gini(h, half), lmk_stat_gini(h, one))
  expect_equal(lmk_stat_bowley(h, half), lmk_stat_bowley(h, one))
  expect_equal(
    lmk_stat_gini_simpson(species, half),
    lmk_stat_gini_simpson(species, one)
  )
})

test_that("the example gives the hand computed h statistics", {
  h_a <- c(10, 20, 30)
  h_b <- c(12, 18)
  w_a <- rep(1, 3)
  w_b <- rep(1, 2)
  expect_equal(lmk_stat_mean(h_a, w_a), 20)
  expect_equal(lmk_stat_mean(h_b, w_b), 15)
  expect_equal(lmk_stat_sd(h_a, w_a), 10)
  expect_equal(round(lmk_stat_sd(h_b, w_b), 4), 4.2426)
  expect_equal(lmk_stat_max(h_a, w_a), 30)
  expect_equal(lmk_stat_max(h_b, w_b), 18)
  expect_equal(round(lmk_stat_gini(h_a, w_a), 4), 0.2222)
  expect_equal(lmk_stat_gini(h_b, w_b), 0.1)
  expect_equal(lmk_stat_bowley(h_a, w_a), NA_real_)
  expect_equal(lmk_stat_bowley(h_b, w_b), NA_real_)
})

test_that("the example gives the hand computed Gini-Simpson index", {
  species_a <- c("pine", "pine", "spruce")
  species_b <- c("birch", "birch")
  expect_equal(round(lmk_stat_gini_simpson(species_a, rep(1, 3)), 4), 0.6667)
  expect_equal(lmk_stat_gini_simpson(species_b, rep(1, 2)), 0)
})
