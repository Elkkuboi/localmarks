# localmarks

localmarks computes local indices of a marked point pattern, such as a map of
trees. For each reference point, it finds the points within a radius and
summarises their marks. For a map of trees, this gives for example the
volume per area, the mean height or the mix of species around the point.
localmarks can also look for gaps in the pattern with a donut test.

## Installation

localmarks needs the divspot package, which is not on CRAN. The GitHub
repository of divspot is private, so ask its author for access and make a
[GitHub token](https://github.com/settings/tokens) with the `repo` scope.
divspot is built from source, which on Windows needs
[Rtools](https://cran.r-project.org/bin/windows/Rtools/). localmarks is tested
with one commit of divspot, so install that commit:

``` r
install.packages(c(
  "remotes", "knitr", "rmarkdown",
  "Rcpp", "RcppParallel", "dplyr", "igraph", "spatstat.explore", "terra"
))
Sys.setenv(GITHUB_PAT = "your GitHub token")
remotes::install_github(
  "antiphon/divspot@ead26a7a2f743c69dceecf2cb7d3360ba8d5a835"
)
remotes::install_github("Elkkuboi/localmarks", build_vignettes = TRUE)
```

The first command installs remotes and the packages that divspot and the
vignette need.
The token is set for the whole session, because the install of localmarks
also checks the commit of divspot on GitHub. `build_vignettes = TRUE`
installs the vignette, which also needs pandoc. pandoc comes with RStudio.

## Example

Five trees stand in a row, and there are two reference points: A at x = 0
and B at x = 7.5. The indices are computed from the trees within 4 m of each
reference point.

``` r
library(localmarks)

trees <- data.frame(
  x = c(1, 2, 3, 7, 8),
  y = 0,
  height = c(10, 20, 30, 28, 32),
  volume = c(0.1, 0.3, 0.8, 0.7, 0.9),
  species = c("spruce", "spruce", "birch", "birch", "birch")
)
reference_points <- data.frame(x = c(0, 7.5), y = 0)

nb <- lmk_neighbourhoods(trees$x, trees$y, r = 4, at = reference_points)
lmk_indices(
  trees, nb,
  total = "volume", value = "height", class = "species", stats = "mean"
)
#>     x y r n  intensity covered volume_per_area height_mean species_gini_simpson
#> 1 0.0 0 4 3 0.05968310       1      0.02387324          20            0.6666667
#> 2 7.5 0 4 2 0.03978874       1      0.03183099          30            0.0000000
```

There is one row for each reference point. A has trees 1, 2 and 3 within
4 m, and B has trees 4 and 5. `volume_per_area` is the volume of these trees
divided by the area of the circle. `height_mean` is their mean height.
`species_gini_simpson` is the share of their pairs that are of different
species.

The vignette goes through the steps one at a time. It also shows indices
around each tree, weights by distance, zones and the donut test for gaps:

``` r
vignette("localmarks")
```
