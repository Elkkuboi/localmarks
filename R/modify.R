#' Weight the neighbours by distance
#'
#' Gives each neighbour the weight `weight(d)`, where `d` is its distance from
#' the reference point. The area of each neighbourhood becomes the weighted
#' area of the circle, which is the integral of `weight(d) * 2 * pi * d` from
#' 0 to the radius.
#'
#' @param nb Neighbourhoods from [lmk_neighbourhoods()].
#' @param weight Function that takes distances and returns their weights.
#' @return The neighbourhoods with the new weights and areas.
#' @examples
#' x <- c(0, 1, 2, 5, 6)
#' y <- c(0, 0, 0, 0, 0)
#' nb <- lmk_neighbourhoods(x, y, r = 1.5)
#' lmk_set_weights(nb, function(d) exp(-d^2 / 2))
#' @export
lmk_set_weights <- function(nb, weight) {
  nb$pairs$w <- weight(nb$pairs$d)
  ring <- function(d) weight(d) * 2 * pi * d
  area <- stats::integrate(ring, 0, nb$r)$value
  nb$area <- rep(area, nrow(nb$at))
  return(nb)
}

#' Keep only the neighbours in the same zone
#'
#' Drops the neighbours that are in another zone than the reference point,
#' for example in another stand. The areas of the neighbourhoods are not
#' changed, so the densities are too small close to the border of a zone.
#'
#' @param nb Neighbourhoods from [lmk_neighbourhoods()].
#' @param zone Zone of each point.
#' @param zone_at Zone of each reference point. The default works when the
#'   points are their own reference points.
#' @return The neighbourhoods without the neighbours in another zone.
#' @examples
#' x <- c(0, 1, 2, 5, 6)
#' y <- c(0, 0, 0, 0, 0)
#' nb <- lmk_neighbourhoods(x, y, r = 1.5)
#' lmk_cut_by_zone(nb, zone = c("a", "a", "b", "b", "b"))
#' @export
lmk_cut_by_zone <- function(nb, zone, zone_at = zone) {
  same <- zone[nb$pairs$to] == zone_at[nb$pairs$from]
  nb$pairs <- nb$pairs[which(same), ]
  return(nb)
}
