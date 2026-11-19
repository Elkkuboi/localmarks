#' Grid points over a rectangle
#'
#' Centres of the square cells that fit inside the rectangle, starting from
#' the lower limits. The cells cover the whole rectangle when its sides are
#' multiples of `step`.
#'
#' @param x_range Lower and upper limit of x, a vector of length two.
#' @param y_range Lower and upper limit of y, a vector of length two.
#' @param step Side of a cell, in the unit of coordinates.
#' @return A data frame with columns `x` and `y`, one row per grid point.
#' @examples
#' lmk_grid_points(c(0, 30), c(0, 20), step = 10)
#' @export
lmk_grid_points <- function(x_range, y_range, step) {
  xs <- seq(x_range[1] + step / 2, x_range[2] - step / 2, by = step)
  ys <- seq(y_range[1] + step / 2, y_range[2] - step / 2, by = step)
  grid <- expand.grid(x = xs, y = ys)
  return(grid)
}
