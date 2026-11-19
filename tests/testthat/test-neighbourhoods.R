test_that("the example gives the hand written neighbourhood", {
  nb <- lmk_neighbourhoods(
    example_points$x, example_points$y,
    r = 1.5, at = example_at
  )
  expect_equal(nb, example_nb())
})

test_that("points exactly at the radius are neighbours", {
  nb <- lmk_neighbourhoods(
    example_points$x, example_points$y,
    r = 1, at = example_at
  )
  expect_equal(sum_by_point(nb, rep(1, 5)), c(3, 2))
})

test_that("without reference points each point is its own neighbour", {
  nb <- lmk_neighbourhoods(example_points$x, example_points$y, r = 1.5)
  own <- nb$pairs[nb$pairs$from == nb$pairs$to, ]
  expect_equal(own$from, 1:5)
  expect_equal(own$d, rep(0, 5))
})
