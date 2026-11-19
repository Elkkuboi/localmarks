#' Weighted mean
#'
#' The mean of the values, where each value counts in proportion to its
#' weight.
#'
#' @param v Values of the neighbours, a numeric vector.
#' @param w Weights of the neighbours, positive numbers, one for each value.
#' @return A single number.
#' @examples
#' lmk_stat_mean(c(10, 20, 30), c(1, 1, 2))
#' @export
lmk_stat_mean <- function(v, w) {
  m <- sum(w * v) / sum(w)
  return(m)
}

#' Weighted standard deviation
#'
#' The standard deviation of the values around their weighted mean. The
#' effective number of values, `sum(w)^2 / sum(w^2)`, takes the place of the
#' number of values, so equal weights give the same result as [stats::sd()].
#'
#' @inheritParams lmk_stat_mean
#' @return A single number, or `NA` when there are fewer than two values.
#' @examples
#' lmk_stat_sd(c(10, 20, 30), c(1, 1, 2))
#' @export
lmk_stat_sd <- function(v, w) {
  if (length(v) < 2) {
    return(NA_real_)
  }
  m <- lmk_stat_mean(v, w)
  n <- sum(w)^2 / sum(w^2)
  s <- sqrt(sum(w * (v - m)^2) / sum(w) * n / (n - 1))
  return(s)
}

#' Largest value
#'
#' The largest of the values. The weights are not used.
#'
#' @inheritParams lmk_stat_mean
#' @return A single number.
#' @examples
#' lmk_stat_max(c(10, 20, 30), c(1, 1, 2))
#' @export
lmk_stat_max <- function(v, w) {
  return(max(v))
}

#' Weighted Gini coefficient
#'
#' The Gini coefficient of the values, a measure of how unequal they are. It
#' is 0 when all values are equal and grows towards 1 as the values become
#' more unequal. Each value counts in proportion to its weight.
#'
#' @inheritParams lmk_stat_mean
#' @return A single number, or `NA` when there are fewer than two values or
#'   the weighted mean is zero.
#' @examples
#' lmk_stat_gini(c(10, 20, 30), c(1, 1, 2))
#' @export
lmk_stat_gini <- function(v, w) {
  if (length(v) < 2) {
    return(NA_real_)
  }
  o <- order(v)
  v <- v[o]
  p <- w[o] / sum(w)
  m <- sum(p * v)
  if (m == 0) {
    return(NA_real_)
  }
  cum_p <- cumsum(p)
  g <- sum(p * v * (2 * cum_p - p - 1)) / m
  return(g)
}

#' Weighted Bowley skewness
#'
#' Bowley's quartile skewness `(Q3 + Q1 - 2 * Q2) / (Q3 - Q1)`, where Q1, Q2
#' and Q3 are the weighted quartiles of the values. It is 0 when the quartiles
#' lie symmetrically around the median and it is always between -1 and 1.
#' With equal weights the quartiles are those of [stats::quantile()].
#'
#' @inheritParams lmk_stat_mean
#' @return A single number, or `NA` when there are fewer than four values or
#'   the first and the third quartile are equal.
#' @examples
#' lmk_stat_bowley(c(10, 12, 18, 20, 30), c(1, 1, 1, 1, 2))
#' @export
lmk_stat_bowley <- function(v, w) {
  if (length(v) < 4) {
    return(NA_real_)
  }
  q <- weighted_quantile(v, w, c(0.25, 0.5, 0.75))
  if (q[3] == q[1]) {
    return(NA_real_)
  }
  b <- (q[3] + q[1] - 2 * q[2]) / (q[3] - q[1])
  return(b)
}

#' Gini-Simpson index
#'
#' The share of pairs of two different neighbours that belong to different
#' classes, where each pair counts in proportion to the product of its two
#' weights. It is 0 when all neighbours belong to the same class and 1 when
#' every neighbour belongs to a class of its own.
#'
#' @param v Classes of the neighbours, a vector.
#' @inheritParams lmk_stat_mean
#' @return A single number, or `NA` when there are fewer than two values.
#' @examples
#' lmk_stat_gini_simpson(c("pine", "pine", "spruce"), c(1, 1, 1))
#' @export
lmk_stat_gini_simpson <- function(v, w) {
  if (length(v) < 2) {
    return(NA_real_)
  }
  # Same as (1 - sum(P^2)) / (1 - sum(p^2)), but exactly 0 for one class
  share <- rowsum(w, v)
  gs <- (sum(share)^2 - sum(share^2)) / (sum(w)^2 - sum(w^2))
  return(gs)
}

# Weighted quantiles by linear interpolation between the sorted values
weighted_quantile <- function(v, w, probs) {
  # Equal values are sorted by weight, so the row order does not matter
  o <- order(v, w)
  v <- v[o]
  w <- w[o]
  n <- length(v)
  cum_w <- cumsum(w)
  pos <- (cum_w - w / 2 - w[1] / 2) / (cum_w[n] - w[1] / 2 - w[n] / 2)
  q <- stats::approx(pos, v, xout = probs)$y
  return(q)
}
