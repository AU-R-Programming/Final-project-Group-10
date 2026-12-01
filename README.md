# SPIDER

STAT 6210 — R Programming for Data Science  
Final Project — Group 10  
Auburn University

## Overview

SPIDER is an R package for identifying alternative sparse regression models through predictor screening, iterative model growth, candidate sampling, and quantile-based retention.

## Installation

```r
install.packages("remotes")

remotes::install_github(
    "AU-R-Programming/Final-project-Group-10"
)
```

The repository is private during development and requires authorized GitHub access.

## Example

```r
library(spider)

set.seed(123)

X <- matrix(rnorm(100), nrow = 20, ncol = 5)
y <- rnorm(20)

result <- spider(
    y = y,
    X = X,
    p_max = 3,
    q = 0.5,
    m = 10,
    seed = 123
)

result$group
result$criteria
result$selected_group
```

## Authors

- Christopher Boll
- Patricia Quino Gutierrez
- Mohtasim Hadi Rafi

## License

MIT License
