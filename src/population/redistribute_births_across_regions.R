# Redistribute national projected births by maternal age across regions.
#
# Multiply births by regional shares with the same year and simulation ID.
# Apply each share to all maternal ages, preserving complete forecast paths.

# Init --------------------------------------------------------------------

library(yaml)
library(dplyr)
library(readr)

# Constants ---------------------------------------------------------------

setwd(".")
paths <- list()
paths$input <- list(
  births = "./out/fertility-projection-births-maternal_age.csv",
  shares = "./out/fertility-forecast-birthshares-year_region_sim.csv",
  config.yaml = "./cfg/config.yaml"
)
paths$output <- list(
  births = "./out/population-projection-births-maternal_age_region.csv"
)
config <- read_yaml(paths$input$config.yaml)
cnst <- within(list(), {
  years <- seq.int(config$forecast$jumpoff + 1, config$forecast$target)
  nsim <- config$simulations$nsim
})

# Read and validate paths -------------------------------------------------

births <- read_csv(paths$input$births, show_col_types = FALSE)
shares <- read_csv(paths$input$shares, show_col_types = FALSE)
regions <- sort(unique(shares$region))

stopifnot(
  !anyNA(births),
  !anyNA(shares),
  all(is.finite(births$births)),
  all(births$births >= 0),
  all(is.finite(shares$share)),
  all(shares$share >= 0 & shares$share <= 1),
  !anyDuplicated(births[c("year", "sim", "maternal_age")]),
  !anyDuplicated(shares[c("year", "sim", "region")]),
  setequal(births$year, cnst$years),
  setequal(shares$year, cnst$years),
  setequal(births$sim, seq_len(cnst$nsim)),
  setequal(shares$sim, seq_len(cnst$nsim)),
  all(births$year == config$forecast$jumpoff + births$h),
  all(shares$year == config$forecast$jumpoff + shares$h),
  nrow(births) == length(cnst$years) * cnst$nsim *
    length(unique(births$maternal_age)),
  length(regions) > 0,
  nrow(shares) == length(cnst$years) * cnst$nsim * length(regions)
)
share_totals <- shares |>
  group_by(year, sim) |>
  summarise(share = sum(share), .groups = "drop")
stopifnot(all(abs(share_totals$share - 1) < 1e-10))

# Export ------------------------------------------------------------------

# Write one region at a time rather than materialising all regional births.
# Shares sum to one, so each year/simulation/maternal-age total is preserved.
for (i in seq_along(regions)) {
  regional_shares <- shares |>
    filter(region == regions[i]) |>
    select(year, sim, region, share)
  regional_births <- births |>
    left_join(regional_shares, by = c("year", "sim"),
              relationship = "many-to-one") |>
    mutate(births = births * share) |>
    select(year, h, sim, maternal_age, region, births)
  stopifnot(!anyNA(regional_births), all(is.finite(regional_births$births)))
  write_csv(regional_births, paths$output$births, append = i > 1)
}
