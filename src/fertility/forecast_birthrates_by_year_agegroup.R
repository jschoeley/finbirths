# Forecast Finnish ASFRs
#
# Perform the forecasts using the Postponement Scenario Model (PPS) from
# the PFS package. This models a stochastic scenario whereby TFR and
# tempo adjusted TFR eventually converge.

# Init --------------------------------------------------------------------

library(yaml)
library(dplyr)
library(pfs)
library(readr)

# Constants ---------------------------------------------------------------

# input and output paths
setwd(".")
paths <- list()
paths$input <- list(
  asfrs_input = "./dat/fertility/fertility-download-birthrates-year_age.csv"
)
paths$output <- list(
  asfrs_forecast = "./out/fertility-forecast-birthrates-year_agegroup_sim.csv"
)

config <- read_yaml("./cfg/config.yaml")

# constants specific to this analysis
cnst <- within(list(), {
  asfr_scaler <- 1e-3
  age_groups <- c(15, 20, 25, 30, 35, 40, 45)
})

# Load Finnish ASFRs ------------------------------------------------------

asfrs_input <-
  read_csv(paths$input$asfrs_input) |>
  # rescale to births per 1 person-year
  mutate(asfr = asfr * cnst$asfr_scaler)

# select jumpoff-ASFRs
jumpoff_asfrs <-
  asfrs_input |>
  filter(year == config$forecast$jumpoff) |>
  pull(asfr)


# Analyse timeseries ------------------------------------------------------


asfrs_input |>
  split(asfrs_input$age) |>
  lapply(function (x) as.ts(x$asfr)) %>%
  do.call('ts.union', .) |>
  pacf(lag.max = 4)


# Forecast ASFRs ----------------------------------------------------------

cat("Forecast ASFRs.\n")

# define forecast object
forecast_definition <-
  DefineForecast(
    jumpoff_asfrs = jumpoff_asfrs,
    forecast_horizon = config$forecast$h,
    ages = cnst$age_groups,
    wlast = config$forecast$wlast,
    target_tfr = config$forecast$target_tfr,
    target_mab = config$forecast$target_mab,
    asfr_growth_rate = config$forecast$asfr_growth_rate,
    timestep_of_steepest_growth = config$forecast$timestep_of_steepest_growth,
    randomness = 'finland1995-2024'
  )

# predict target ASFRs
target_asfrs <-
  PredictTargetASFRs(forecast_definition)

# predict trajectory towards the target ASFRs
trajectory <-
  PredictTrajectoryToTargetASFRs(
    forecast_definition,
    target_asfrs$optimized_target_asfrs
  )

# make the forecast simulations
sim_asfrs <-
  SampleRandomWalkASFRs(
    forecast_definition,
    trajectory,
    nsim = config$simulations$nsim
  )

sim_asfrs <-
  sim_asfrs |>
  array2DF() |>
  rename(asfr = Value) |>
  mutate(sim = as.numeric(sim), h = as.numeric(h))

# Export ------------------------------------------------------------------

# export results of analysis
write_csv(sim_asfrs, file = paths$output$asfrs_forecast)
