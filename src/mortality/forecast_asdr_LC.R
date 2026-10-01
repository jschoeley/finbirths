# Forecast national age- and sex-specific death rates with Lee-Carter.
#
# Fit separate log-Poisson Lee-Carter models by sex to deaths and central
# exposures, then simulate period-index paths with a random walk with drift.

# Init --------------------------------------------------------------------

library(yaml)
library(dplyr)
library(readr)
library(StMoMo)

# Constants ---------------------------------------------------------------

# input and output paths
setwd(".")
paths <- list()
paths$input <- list(
  deaths = "./dat/mortality/finnish_deaths_by_age_sex_year.csv",
  population = "./dat/population/finnish_population_by_age_year_sex.csv",
  config.yaml = "./cfg/config.yaml"
)
paths$output <- list(
  forecast = "./out/mortality-forecast-asdr-age_sex.csv"
)

# global configuration
config <- read_yaml(paths$input$config.yaml)

# constants specific to this analysis
cnst <- within(list(), {
  ages <- 0:100
  years <- 1980:config$forecast$jumpoff
  sexes <- c("Males", "Females")
})

# Prepare deaths and central exposures ------------------------------------

deaths <- read_csv(paths$input$deaths, show_col_types = FALSE)

exposures <- read_csv(paths$input$population, show_col_types = FALSE) |>
  arrange(sex, age, year) |>
  group_by(sex, age) |>
  mutate(exposure = (lag(population) + population) / 2) |>
  ungroup() |>
  select(year, age, sex, exposure)

mortality <- deaths |>
  inner_join(exposures, by = c("year", "age", "sex")) |>
  filter(
    year %in% cnst$years,
    age %in% cnst$ages,
    sex %in% cnst$sexes
  ) |>
  arrange(sex, age, year)

expected_rows <- length(cnst$years) * length(cnst$ages) * length(cnst$sexes)

stopifnot(
  config$forecast$target - config$forecast$jumpoff == config$forecast$h,
  config$forecast$h >= 1,
  config$simulations$nsim >= 1,
  length(config$simulations$seed) == 1,
  nrow(mortality) == expected_rows,
  !anyDuplicated(mortality[c("year", "age", "sex")]),
  !anyNA(mortality),
  all(mortality$deaths >= 0),
  all(mortality$exposure > 0)
)

# Fit and simulate Lee-Carter models --------------------------------------

set.seed(config$simulations$seed)

sim_asdrs <- array(
  NA_real_,
  dim = c(
    length(cnst$ages),
    config$forecast$h,
    config$simulations$nsim,
    length(cnst$sexes)
  ),
  dimnames = list(
    age = cnst$ages,
    h = seq_len(config$forecast$h),
    sim = seq_len(config$simulations$nsim),
    sex = cnst$sexes
  )
)

for (sex_index in seq_along(cnst$sexes)) {
  selected_sex <- cnst$sexes[sex_index]
  mortality_sex <- mortality |>
    filter(sex == selected_sex) |>
    arrange(age, year)

  deaths_matrix <- matrix(
    mortality_sex$deaths,
    nrow = length(cnst$ages),
    byrow = TRUE,
    dimnames = list(cnst$ages, cnst$years)
  )
  exposure_matrix <- matrix(
    mortality_sex$exposure,
    nrow = length(cnst$ages),
    byrow = TRUE,
    dimnames = list(cnst$ages, cnst$years)
  )

  fit_lc <- fit(
    lc(link = "log"),
    Dxt = deaths_matrix,
    Ext = exposure_matrix,
    ages = cnst$ages,
    years = cnst$years,
    verbose = FALSE
  )

  stopifnot(!fit_lc$fail, fit_lc$conv)

  simulation <- simulate(
    fit_lc,
    nsim = config$simulations$nsim,
    h = config$forecast$h,
    jumpchoice = "fit",
    kt.method = "mrwd"
  )

  stopifnot(
    identical(as.integer(simulation$ages), cnst$ages),
    identical(
      as.integer(simulation$years),
      seq.int(config$forecast$jumpoff + 1, config$forecast$target)
    ),
    all(is.finite(simulation$rates)),
    all(simulation$rates >= 0)
  )

  sim_asdrs[,,, sex_index] <- simulation$rates
}

forecast_asdr <- sim_asdrs |>
  array2DF() |>
  rename(asdr = Value) |>
  mutate(
    year = as.numeric(h) + config$forecast$jumpoff,
    h = as.numeric(h),
    age = as.numeric(age),
    sim = as.numeric(sim),
    sex = as.character(sex)
  ) |>
  relocate(year, h, age, sex, sim, asdr)

stopifnot(
  !anyNA(forecast_asdr),
  all(is.finite(forecast_asdr$asdr)),
  all(forecast_asdr$asdr >= 0)
)

# Export ------------------------------------------------------------------

write_csv(forecast_asdr, file = paths$output$forecast)
