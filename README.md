
<!-- README.md is generated from README.Rmd. Please edit that file -->

# SimpleGeneticAlgorithm

<!-- badges: start -->

<!-- badges: end -->

The goal of SimpleGeneticAlgorithm is to optimize statistical functions
by attempting to find the minimum values.

## Installation

You can install the development version of SimpleGeneticAlgorithm from
[GitHub](https://github.com/) with:

``` r
# install.packages("pak")
pak::pak("Hurfaderfagerf/SimpleGeneticAlgorithm")
```

## Example

This is a basic example which shows you how to solve a common problem:

``` r
library(SimpleGeneticAlgorithm)
func1 <- function(theta1,theta2) {
  (theta1-1)^2 + (theta2 - 2)^2
}
geneticAlgorithm(func1)
#>          [,1]     [,2]         [,3]
#> [1,] 1.003668 2.011128 0.0001372784
```
