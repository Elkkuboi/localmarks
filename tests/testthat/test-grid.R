test_that("grid points are cell centres", {
  g <- lmk_grid_points(c(-300, 300), c(-300, 300), step = 10)
  expect_equal(nrow(g), 60 * 60)
  expect_equal(min(g$x), -295)
  expect_equal(max(g$x), 295)
})
