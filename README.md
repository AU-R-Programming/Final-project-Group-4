
<!-- README.md is generated from README.Rmd. Please edit that file -->

# spider

`spider` implements the SPIDER model-search algorithm for building a
structured collection of sparse linear regression models.

## Installation

``` r
# install.packages("remotes")
remotes::install_github("AU-R-Programming/Final-project-Group-4")
```

## Example

``` r
library(spider)
set.seed(1)
X <- matrix(rnorm(200 * 8), 200, 8)
y <- X[, 1] - X[, 2] + rnorm(200)
fit <- spider(y, X, p_max = 3, q = 0.5, m = 20, seed = 42)
fit$group[[2]][fit$selected_group[[2]], ]
#>      [,1] [,2]
#> [1,]    1    2
#> [2,]    2    3
#> [3,]    2    6
fit$meta$stop_reason
#> [1] "reached p_max"
```
