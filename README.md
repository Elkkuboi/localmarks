# localmarks

localmarks computes local indices of a marked point pattern, such as a map of
trees. It finds the neighbours of each reference point within a radius and
computes sums and statistics of their marks.

## Installation

localmarks needs the divspot package. It is not on CRAN, and its GitHub
repository is private, so you need access to it from its author. divspot in
turn needs dplyr, igraph, spatstat.explore and terra.

``` r
install.packages(c("remotes", "dplyr", "igraph", "spatstat.explore", "terra"))
remotes::install_github("antiphon/divspot")
remotes::install_github("Elkkuboi/localmarks")
```

## Example

``` r
library(localmarks)

trees <- data.frame(
  x = c(0, 1, 2, 5, 6),
  y = 0,
  h = c(10, 20, 30, 12, 18),
  ba = c(0.01, 0.03, 0.05, 0.02, 0.02)
)
at <- data.frame(x = c(1, 5.5), y = 0)

nb <- lmk_neighbourhoods(trees$x, trees$y, r = 1.5, at = at)
lmk_indices(trees, nb, total = "ba", value = "h", stats = c("mean", "max"))
#>     x y   r n intensity covered ba_per_area h_mean h_max
#> 1 1.0 0 1.5 3 0.4244132       1 0.012732395     20    30
#> 2 5.5 0 1.5 2 0.2829421       1 0.005658842     15    18
```

## Forest example

``` r
trees$ba   <- pi * (trees$DBH / 200)^2
trees$con  <- trees$Species %in% 1:2
trees$dead <- trees$Status == "Dead"
grid <- lmk_grid_points(c(-300, 300), c(-300, 300), step = 10)
grid <- grid[grid$x^2 + grid$y^2 <= 300^2, ]
nb   <- lmk_neighbourhoods(trees$X, trees$Y, r = 20, at = grid)
res  <- lmk_indices(trees, nb, total = c("ba", "con", "dead"),
                    value = c("DBH", "H"), class = "Species", per = 1e4)
```
