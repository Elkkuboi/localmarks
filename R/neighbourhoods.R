#' Neighbourhoods of reference points
#'
#' Finds for each reference point its neighbours, the points that are at most
#' `r` away from it. When `at` is `NULL`, the points themselves are the
#' reference points, and each point is then also its own neighbour.
#'
#' @param x,y Coordinates of the points.
#' @param r Radius of the neighbourhood, in the unit of coordinates.
#' @param at Reference points, a data frame with columns `x` and `y`. `NULL`
#'   uses the points themselves.
#' @return A list with the elements
#'   * `pairs`: a data frame with one row for each reference point and
#'     neighbour, with columns `from` (number of the reference point), `to`
#'     (row of the point), `d` (distance) and `w` (weight, 1),
#'   * `area`: area of the neighbourhood of each reference point, `pi * r^2`,
#'   * `at`: `x` and `y` of the reference points,
#'   * `r`: the radius,
#'   * `self`: `TRUE` when the points are their own reference points.
#' @examples
#' x <- c(0, 1, 2, 5, 6)
#' y <- c(0, 0, 0, 0, 0)
#' at <- data.frame(x = c(1, 5.5), y = 0)
#' lmk_neighbourhoods(x, y, r = 1.5, at = at)
#' @export
lmk_neighbourhoods <- function(x, y, r, at = NULL) {
  self <- is.null(at)
  if (self) {
    at <- data.frame(x = x, y = y)
  } else {
    at <- data.frame(x = at$x, y = at$y)
  }
  pairs <- find_pairs(as.matrix(at), cbind(x, y), r)
  pairs$w <- rep(1, nrow(pairs))
  nb <- list(
    pairs = pairs,
    area = rep(pi * r^2, nrow(at)),
    at = at,
    r = r,
    self = self
  )
  return(nb)
}

# Rows of the points that are at most r away from each reference point
find_neighbours <- function(from_xy, to_xy, r) {
  # divspot gives import warnings of its own when it is first loaded
  neighbours <- suppressWarnings(
    divspot::ds_compute_geometric_graph_from_to(from_xy, to_xy, r * (1 + 1e-9))
  )
  return(neighbours)
}

# Number of points that are at most r away from each reference point
count_within <- function(from_xy, to_xy, r) {
  n <- lengths(find_neighbours(from_xy, to_xy, r))
  return(n)
}

# Pairs of points that are at most r apart, and their distances
find_pairs <- function(from_xy, to_xy, r) {
  neighbours <- find_neighbours(from_xy, to_xy, r)
  from <- rep(seq_along(neighbours), lengths(neighbours))
  to <- unlist(neighbours)
  o <- order(from, to)
  from <- from[o]
  to <- to[o]
  dx <- from_xy[from, 1] - to_xy[to, 1]
  dy <- from_xy[from, 2] - to_xy[to, 2]
  pairs <- data.frame(from = from, to = to, d = sqrt(dx^2 + dy^2))
  return(pairs)
}
