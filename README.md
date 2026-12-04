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
## Additional Functionality

The package also provides:

- `print()` and `summary()` methods for SPIDER search objects.
- `plot()` for criterion distributions and model counts.
- `extract_models()` for tidy model extraction.
- `simulate_spider_data()` for reproducible correlated Gaussian data.
- `rashomon_set()` for the models within a stated Delta AIC of the best.
- `jaccard_distance()` for comparing the predictor sets of models.
- `spider(..., gamma = )` for rank-weighted candidate sampling; the default
  `gamma = 0` is the unchanged baseline.

The package vignette demonstrates the simulation study, real-data analysis, and comparison of baseline and rank-weighted SPIDER.

## Authors

- Christopher Boll
- Patricia Quino Gutierrez
- Mohtasim Hadi Rafi

## License

MIT License
