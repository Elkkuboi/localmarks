# Hand computed smallest example: five points on a line, two reference points
example_points <- data.frame(
  x = c(0, 1, 2, 5, 6),
  y = 0,
  h = c(10, 20, 30, 12, 18),
  ba = c(0.01, 0.03, 0.05, 0.02, 0.02),
  species = c("pine", "pine", "spruce", "birch", "birch")
)

example_at <- data.frame(x = c(1, 5.5), y = 0)

# Neighbourhood of the example at radius 1.5, written out by hand
example_nb <- function() {
  pairs <- data.frame(
    from = c(1, 1, 1, 2, 2),
    to = c(1, 2, 3, 4, 5),
    d = c(1, 0, 1, 0.5, 0.5),
    w = 1
  )
  nb <- list(
    pairs = pairs,
    area = rep(pi * 1.5^2, 2),
    at = example_at,
    r = 1.5,
    self = FALSE
  )
  return(nb)
}
