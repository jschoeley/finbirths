# Analyse multivariate timeseries of birthrates by agegroup
#
# Perform some basic timeseries analysis on the matrix of birthrates
# by year and agegroup. The goal is to identify a suitable structure for
# the errors.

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
  asfrs_analysis = "./out/fertility-diagnostic-birthrates-year_agegroup_sim.pdf"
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
