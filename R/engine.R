# Sum of w * v over the neighbours of each reference point
sum_by_point <- function(nb, v) {
  pairs <- nb$pairs
  sums <- rowsum(pairs$w * v[pairs$to], pairs$from, na.rm = TRUE)
  out <- numeric(nrow(nb$at))
  out[as.integer(rownames(sums))] <- sums[, 1]
  return(out)
}

# Value of stat(v, w) over the neighbours of each reference point
stat_by_point <- function(nb, v, stat) {
  pairs <- nb$pairs
  v <- v[pairs$to]
  keep <- !is.na(v) & pairs$w > 0
  rows <- split(which(keep), pairs$from[keep])
  values <- vapply(rows, function(i) stat(v[i], pairs$w[i]), numeric(1))
  out <- rep(NA_real_, nrow(nb$at))
  out[as.integer(names(rows))] <- values
  return(out)
}
