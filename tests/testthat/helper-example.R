# Hand computed smallest example: five points on a line, two reference points
example_points <- data.frame(
  x = c(0, 1, 2, 5, 6),
  y = 0,
  h = c(10, 20, 30, 12, 18),
  ba = c(0.01, 0.03, 0.05, 0.02, 0.02),
  species = c("pine", "pine", "spruce", "birch", "birch")
)

example_at <- data.frame(x = c(1, 5.5), y = 0)
