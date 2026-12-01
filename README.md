# localmarks

localmarks computes local indices of a marked point pattern, such as a map of
trees. It finds the neighbours of each reference point within a radius and
computes sums and statistics of their marks.

## Installation

localmarks needs the divspot package. It is not on CRAN, and its GitHub
repository is private, so you need access to it from its author. divspot in
turn needs dplyr, igraph, spatstat.explore and terra. localmarks is tested
with one commit of divspot, so install that commit:

``` r
install.packages(c("remotes", "dplyr", "igraph", "spatstat.explore", "terra"))
remotes::install_github(
  "antiphon/divspot@ead26a7a2f743c69dceecf2cb7d3360ba8d5a835"
)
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

## Donut

`lmk_donut()` looks for gaps. It places a donut around each reference point:
an inner disc of radius `r` and around it a ring of the same area. Where the
points are evenly spread, about half of the points of the donut are in the
ring, and in the middle of a gap almost all of them are. `p` is the posterior
probability that the share of the ring is greater than `theta0`.

``` r
set.seed(1)
trees <- data.frame(x = runif(3000, 0, 200), y = runif(3000, 0, 200))
trees <- trees[(trees$x - 100)^2 + (trees$y - 100)^2 > 15^2, ]
at <- data.frame(x = c(100, 50), y = c(100, 50))
lmk_donut(trees$x, trees$y, r = 13, at = at, theta0 = 0.85)
#>     x   y  r n_in n_ring            p
#> 1 100 100 13    0     32 9.953138e-01
#> 2  50  50 13   44     40 4.294601e-16
```

The first reference point is in the middle of a gap of radius 15 and the
second one is among the trees. On a grid, `p` is high in the middle of the
gap:

``` r
grid <- lmk_grid_points(c(25, 175), c(25, 175), step = 1)
res <- lmk_donut(trees$x, trees$y, r = 13, at = grid, theta0 = 0.85)
p <- matrix(res$p, nrow = 150)
image(unique(grid$x), unique(grid$y), p, asp = 1, xlab = "x", ylab = "y",
      col = hcl.colors(12, "Blues", rev = TRUE))
points(trees$x, trees$y, pch = ".")
```

`lmk_holes()` takes the grid points whose `p` is greater than `prob` and
groups the ones that are close to each other into holes. Here all 37 of them
are within 3.5 of the centre of the gap and make one hole:

``` r
holes <- lmk_holes(res, prob = 0.85)
table(holes$hole)
#>
#>  1
#> 37
```
