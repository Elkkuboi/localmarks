#' Donut test for a gap around reference points
#'
#' Places a donut around each reference point: an inner disc of radius `r`
#' and around it a ring that reaches to the radius `sqrt(2) * r`. The disc and
#' the ring have the same area, so where the points are evenly spread, about
#' half of the points of the donut are in the ring, and in the middle of a gap
#' almost all of them are. Let theta be the share of the points of the donut
#' that are in the ring. With the prior Beta(a, b), the posterior of theta is
#' Beta(`n_ring` + a, `n_in` + b), and `p` is the posterior probability that
#' theta is greater than `theta0`. As elsewhere in the package, a point
#' exactly at a radius is inside it: a point exactly `r` away is in the disc
#' and a point exactly `sqrt(2) * r` away is in the ring. No edge correction
#' is made, so the part of a donut that is outside the mapped area counts as
#' empty.
#'
#' @param x,y Coordinates of the points.
#' @param r Radius of the inner disc, a single number in the unit of
#'   coordinates.
#' @param at Reference points, a data frame with columns `x` and `y`.
#' @param theta0 Limit that theta is compared to, a single number between 0
#'   and 1.
#' @param prior Parameters of the Beta prior, two numbers: first a for the
#'   ring and then b for the disc. They work like imagined points in the ring
#'   and in the disc. The default `c(1, 1)` is the flat prior.
#' @return A data frame with one row for each reference point, in the same
#'   order as in `at`. The columns are `x`, `y`, `r`, `n_in` (number of points
#'   in the disc), `n_ring` (number of points in the ring) and `p`, which is
#'   not rounded. A donut without points gets `NA` for `p`.
#' @examples
#' angle <- seq(0, 2 * pi, length.out = 13)[-13]
#' x <- 1.2 * cos(angle)
#' y <- 1.2 * sin(angle)
#' at <- data.frame(x = c(0, 10), y = 0)
#' lmk_donut(x, y, r = 1, at = at, theta0 = 0.85)
#' @export
lmk_donut <- function(x, y, r, at, theta0, prior = c(1, 1)) {
  check_donut(r, theta0, prior)
  at_xy <- cbind(at$x, at$y)
  xy <- cbind(x, y)
  n_in <- count_within(at_xy, xy, r)
  n_ring <- count_within(at_xy, xy, sqrt(2) * r) - n_in
  p <- stats::pbeta(
    theta0, n_ring + prior[1], n_in + prior[2],
    lower.tail = FALSE
  )
  p[n_in + n_ring == 0] <- NA
  out <- data.frame(
    x = at$x, y = at$y, r = r, n_in = n_in, n_ring = n_ring, p = p
  )
  return(out)
}

# Stop if the radius, theta0 or the prior has a wrong length
check_donut <- function(r, theta0, prior) {
  if (length(r) != 1) {
    stop(
      "r must be a single radius. Call lmk_donut() once for each radius.",
      call. = FALSE
    )
  }
  if (length(theta0) != 1) {
    stop("theta0 must be a single number.", call. = FALSE)
  }
  if (length(prior) != 2) {
    stop("prior must be two numbers, first a and then b.", call. = FALSE)
  }
  return(invisible(NULL))
}
