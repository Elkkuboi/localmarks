#' Holes of the donut test
#'
#' Groups the hole points of [lmk_donut()] into holes. A hole point is a
#' reference point whose `p` is greater than `prob` at some radius, and its
#' radius is the smallest such radius. Rows of `donut` with the same `x` and
#' `y` are the same reference point. Two hole points are in the same hole
#' when their distance is at most the sum of their radii plus `gap`, and a
#' hole is a group of hole points that are joined in this way, directly or
#' through other hole points. As elsewhere in the package, a pair exactly at
#' the limit is included.
#'
#' @param donut Result of [lmk_donut()]. The results of several radii can be
#'   stacked with `rbind()`.
#' @param prob Limit that `p` is compared to, a single number between 0 and
#'   1.
#' @param gap Distance that is added to the sum of the radii when hole points
#'   are joined, in the unit of coordinates.
#' @param drop Distance from a reference point with an empty donut within
#'   which the hole points are dropped, in the unit of coordinates. A donut
#'   is empty here when it has no points at the largest radius of `donut`, as
#'   it does outside the mapped area. A hole point exactly `drop` away is
#'   dropped. The default 0 drops nothing.
#' @return A data frame with one row for each hole point and the columns `x`,
#'   `y`, `r` (the smallest radius where `p` is greater than `prob`) and
#'   `hole` (number of the hole: 1, 2, ...). The rows are in the order of the
#'   rows of `donut` that give the radii of the hole points, and the holes
#'   are numbered in the order of their first rows. Without hole points the
#'   data frame has no rows.
#' @examples
#' # Twelve points on a circle of radius 1.2 around (0, 0) and twelve on a
#' # circle of radius 2.4 around (10, 0)
#' angle <- seq(0, 2 * pi, length.out = 13)[-13]
#' x <- c(1.2 * cos(angle), 10 + 2.4 * cos(angle))
#' y <- c(1.2 * sin(angle), 2.4 * sin(angle))
#' at <- data.frame(x = c(0, 0.1, 5, 10), y = 0)
#' donut <- rbind(
#'   lmk_donut(x, y, r = 1, at = at, theta0 = 0.85),
#'   lmk_donut(x, y, r = 2, at = at, theta0 = 0.85)
#' )
#' lmk_holes(donut, prob = 0.8)
#' @export
lmk_holes <- function(donut, prob, gap = 0, drop = 0) {
  points <- hole_points(donut, prob)
  if (drop > 0) {
    points <- drop_near_empty(points, donut, drop)
  }
  rownames(points) <- NULL
  if (nrow(points) == 0) {
    return(cbind(points, hole = numeric(0)))
  }
  pairs <- joined_pairs(points, gap)
  points$hole <- number_holes(pairs, nrow(points))
  return(points)
}

# Reference points with p above prob, each at its smallest such radius
hole_points <- function(donut, prob) {
  rows <- which(donut$p > prob)
  rows <- rows[order(donut$r[rows])]
  rows <- rows[!duplicated(donut[rows, c("x", "y")])]
  points <- donut[sort(rows), c("x", "y", "r")]
  return(points)
}

# Hole points that are more than drop away from every empty donut
drop_near_empty <- function(points, donut, drop) {
  empty <- donut$r == max(donut$r) & donut$n_in + donut$n_ring == 0
  empty_xy <- cbind(donut$x[empty], donut$y[empty])
  n_empty <- count_within(cbind(points$x, points$y), empty_xy, drop)
  return(points[n_empty == 0, ])
}

# Pairs of hole points that are at most the sum of their radii + gap apart
joined_pairs <- function(points, gap) {
  xy <- cbind(points$x, points$y)
  pairs <- find_pairs(xy, xy, 2 * max(points$r) + gap)
  limit <- points$r[pairs$from] + points$r[pairs$to] + gap
  # The tolerance of find_neighbours() keeps a pair exactly at the limit
  pairs <- pairs[pairs$d <= limit * (1 + 1e-9), ]
  return(pairs)
}

# Number of the hole of each hole point. The number spreads from a point to
# the points it is paired with until no new points are found
number_holes <- function(pairs, n) {
  joined <- split(pairs$to, factor(pairs$from, levels = seq_len(n)))
  hole <- rep(0, n)
  number <- 0
  for (start in seq_len(n)) {
    if (hole[start] == 0) {
      number <- number + 1
      todo <- start
      while (length(todo) > 0) {
        hole[todo] <- number
        near <- unique(unlist(joined[todo]))
        todo <- near[hole[near] == 0]
      }
    }
  }
  return(hole)
}
