# Forecast the regional composition of Finnish births with stochastic draws.
#
# Fit a correlated random walk with drift to annual centered log-ratio (CLR)
# changes through the jump-off year. Simulate Gaussian innovations using the
# fitted covariance, then invert the CLR transform to obtain regional shares.
# Drift and covariance are held fixed; draws represent process uncertainty.

# Init --------------------------------------------------------------------

library(yaml)
library(dplyr)
library(readr)

# Constants ---------------------------------------------------------------

# input and output paths
setwd(".")
paths <- list()
paths$input <- list(
  births = "./dat/fertility/fertility-download-births-year_region.csv",
  config.yaml = "./cfg/config.yaml"
)
paths$output <- list(
  forecast = "./out/fertility-forecast-birth_share-region.csv"
)

# global configuration
config <- read_yaml(paths$input$config.yaml)

# constants specific to this analysis
cnst <- within(list(), {
  jumpoff <- config$forecast$jumpoff
  h <- config$forecast$h
  nsim <- config$simulations$nsim
})

# Prepare annual compositions ---------------------------------------------

births <- read_csv(paths$input$births) |>
  filter(year <= cnst$jumpoff) |>
  arrange(year, region)

years <- sort(unique(births$year))
regions <- sort(unique(births$region))
nregion <- length(regions)

# Annual differences require consecutive years and complete, positive shares.
stopifnot(
  length(years) >= 3,
  nregion >= 2,
  max(years) == cnst$jumpoff,
  all(diff(years) == 1),
  !anyNA(births),
  all(births$births > 0),
  !anyDuplicated(births[c("year", "region")]),
  all(table(births$year) == nregion),
  cnst$h >= 1,
  cnst$h == as.integer(cnst$h),
  cnst$nsim >= 1,
  cnst$nsim == as.integer(cnst$nsim)
)

# Rows are years, columns are regions in code order.
birth_counts <- matrix(births$births, ncol = nregion, byrow = TRUE)
shares <- birth_counts / rowSums(birth_counts)
clr <- log(shares) - rowMeans(log(shares))

# Fit random walk with drift -----------------------------------------------

changes <- clr[-1, , drop = FALSE] - clr[-nrow(clr), , drop = FALSE]
drift <- colMeans(changes)
innovation_covariance <- cov(changes)

# CLR vectors sum to zero, so their covariance is singular. An eigenvalue
# square root allows simulation without requiring a Cholesky decomposition.
decomposition <- eigen(innovation_covariance, symmetric = TRUE)
covariance_root <- sweep(
  decomposition$vectors,
  2,
  sqrt(pmax(decomposition$values, 0)),
  FUN = "*"
)

# Simulate and invert CLR --------------------------------------------------

state <- matrix(
  clr[nrow(clr), ],
  nrow = cnst$nsim,
  ncol = nregion,
  byrow = TRUE
)
draws <- vector("list", cnst$h)

for (h in seq_len(cnst$h)) {
  innovations <- matrix(rnorm(cnst$nsim * nregion), nrow = cnst$nsim) %*%
    t(covariance_root)
  state <- sweep(state + innovations, 2, drift, FUN = "+")
  state <- state - rowMeans(state)

  # Subtract each draw's maximum before exponentiation for numerical stability.
  weights <- exp(state - apply(state, 1, max))
  proportions <- weights / rowSums(weights)

  draws[[h]] <- tibble(
    year = cnst$jumpoff + h,
    h = h,
    sim = rep(seq_len(cnst$nsim), each = nregion),
    region = rep(regions, times = cnst$nsim),
    share = as.vector(t(proportions))
  )
}

forecast_regioncomposition <- bind_rows(draws)

# Export ------------------------------------------------------------------

write_csv(forecast_regioncomposition, file = paths$output$forecast)
