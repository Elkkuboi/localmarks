#' Local indices of reference points
#'
#' Computes indices from the neighbours of each reference point. A column
#' named in `total` is summed over the neighbours and given per area. A column
#' named in `value` is summarised with statistics such as the mean and, when
#' the points are their own reference points, with the conditional Gini
#' coefficient, which compares the value of each point with the values of its
#' other neighbours. A column named in `class` gives the Gini-Simpson index
#' and, when the points are their own reference points, the mingling index.
#'
#' @param points Data frame of the points, with the rows in the same order as
#'   the coordinates that were given to [lmk_neighbourhoods()].
#' @param nb Neighbourhoods from [lmk_neighbourhoods()].
#' @param total Names of the columns to sum, for example basal area.
#' @param value Names of the columns to summarise with statistics, for example
#'   height.
#' @param class Names of the columns that hold classes, for example species.
#' @param stats Statistics of the `value` columns. `NULL` uses `"mean"`,
#'   `"sd"`, `"max"`, `"gini"` and `"bowley"`, a character vector chooses some
#'   of them, and a named list of functions `function(v, w)` gives your own.
#' @param per Area that the densities are given for. With coordinates in
#'   metres, `per = 1e4` gives the densities per hectare.
#' @return A data frame with one row for each reference point. The first
#'   columns are `x`, `y`, `r`, `n` (sum of the weights of the neighbours,
#'   which is their number when the weights are 1), `intensity` (`n` per area)
#'   and `covered` (1 when there are neighbours, otherwise 0). After them come
#'   `<column>_per_area` for each `total` column, `<column>_<statistic>` and
#'   `<column>_gini_conditional` for each `value` column, and
#'   `<column>_gini_simpson` and `<column>_mingling` for each `class` column.
#'   `<column>_gini_conditional` and `<column>_mingling` are included only when
#'   the points are their own reference points. The conditional Gini
#'   coefficient is the weighted sum of the absolute differences between the
#'   value of the point and the values of its other neighbours, divided by
#'   twice the weighted sum of the values of all its neighbours, the point
#'   itself included. It is `NA` when the point has no other neighbours or the
#'   sum of the values is 0. Mingling is the share of the other neighbours
#'   that are of another class than the point itself. A reference point
#'   without neighbours gets 0 for `n`, `intensity`, `covered` and the
#'   `total` columns and `NA` for the other indices.
#' @examples
#' trees <- data.frame(
#'   x = c(0, 1, 2, 5, 6),
#'   y = 0,
#'   h = c(10, 20, 30, 12, 18),
#'   species = c("pine", "pine", "spruce", "birch", "birch")
#' )
#' nb <- lmk_neighbourhoods(trees$x, trees$y, r = 1.5)
#' lmk_indices(trees, nb, value = "h", class = "species")
#' @export
lmk_indices <- function(points, nb, total = NULL, value = NULL, class = NULL,
                        stats = NULL, per = 1) {
  check_columns(points, c(total, value, class))
  stats <- resolve_stats(stats)
  out <- location_columns(nb, nrow(points), per)
  for (col in total) {
    sums <- sum_by_point(nb, points[[col]])
    out[[paste0(col, "_per_area")]] <- sums / nb$area * per
  }
  for (col in value) {
    for (s in names(stats)) {
      out[[paste0(col, "_", s)]] <- stat_by_point(nb, points[[col]], stats[[s]])
    }
    if (nb$self) {
      out[[paste0(col, "_gini_conditional")]] <-
        conditional_gini(nb, points[[col]])
    }
  }
  for (col in class) {
    v <- points[[col]]
    out[[paste0(col, "_gini_simpson")]] <-
      stat_by_point(nb, v, lmk_stat_gini_simpson)
    if (nb$self) {
      out[[paste0(col, "_mingling")]] <- mingling(nb, v)
    }
  }
  return(out)
}

# Stop if a named column is not in the points
check_columns <- function(points, columns) {
  not_found <- setdiff(columns, names(points))
  if (length(not_found) > 0) {
    stop("Columns not found in points: ", toString(not_found), call. = FALSE)
  }
  return(invisible(NULL))
}

# Statistics to compute, as a named list of functions
resolve_stats <- function(stats) {
  known <- list(
    mean = lmk_stat_mean, sd = lmk_stat_sd, max = lmk_stat_max,
    gini = lmk_stat_gini, bowley = lmk_stat_bowley
  )
  if (is.null(stats)) {
    return(known)
  }
  if (is.list(stats)) {
    return(stats)
  }
  unknown <- setdiff(stats, names(known))
  if (length(unknown) > 0) {
    stop(
      "Unknown statistics: ", toString(unknown), ". Use some of ",
      toString(names(known)), " or give a named list of functions.",
      call. = FALSE
    )
  }
  return(known[stats])
}

# First columns of the result: coordinates, radius, n, intensity, covered
location_columns <- function(nb, n_points, per) {
  n <- sum_by_point(nb, rep(1, n_points))
  out <- data.frame(
    x = nb$at$x,
    y = nb$at$y,
    r = nb$r,
    n = n,
    intensity = n / nb$area * per,
    covered = as.numeric(n > 0)
  )
  return(out)
}

# Share of the weight of the other neighbours that are of another class
mingling <- function(nb, v) {
  pairs <- nb$pairs
  differs <- v[pairs$to] != v[pairs$from]
  keep <- pairs$from != pairs$to & !is.na(differs) & pairs$w > 0
  pairs <- pairs[keep, ]
  differs <- differs[keep]
  w_all <- rowsum(pairs$w, pairs$from)
  w_differs <- rowsum(pairs$w * differs, pairs$from)
  out <- rep(NA_real_, nrow(nb$at))
  out[as.integer(rownames(w_all))] <- w_differs[, 1] / w_all[, 1]
  return(out)
}

# Weighted sum of the absolute differences between the value of each point
# and the values of its other neighbours, divided by twice the weighted sum of
# the values of all its neighbours
conditional_gini <- function(nb, v) {
  pairs <- nb$pairs
  diff <- abs(v[pairs$to] - v[pairs$from])
  keep <- !is.na(diff) & pairs$w > 0
  pairs <- pairs[keep, ]
  diff <- diff[keep]
  # The point itself has diff 0, so it adds only to the sum of the values
  w_others <- rowsum(pairs$w * (pairs$from != pairs$to), pairs$from)
  w_diff <- rowsum(pairs$w * diff, pairs$from)
  w_value <- rowsum(pairs$w * v[pairs$to], pairs$from)
  gini <- w_diff[, 1] / (2 * w_value[, 1])
  gini[w_others[, 1] == 0 | w_value[, 1] == 0] <- NA
  out <- rep(NA_real_, nrow(nb$at))
  out[as.integer(rownames(w_diff))] <- gini
  return(out)
}
