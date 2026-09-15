# Download Finnish deaths by single age, year, and sex.
#
# Query Statistics Finland table 12ag using pxweb.

# Init --------------------------------------------------------------------

library(dplyr)
library(pxweb)
library(readr)

# Constants ---------------------------------------------------------------

# input and output paths
setwd(".")
paths <- list()
paths$input <- list(
  statfinurl = "https://pxdata.stat.fi/PxWeb/api/v1/en/StatFin/kuol/12ag.px"
)
paths$output <- list(
  deaths = "./dat/mortality/finnish_deaths_by_age_sex_year.csv"
)

# constants specific to this analysis
cnst <- within(list(), {
  ages <- sprintf("%03d", 0:112)
  sexes <- c("1", "2")
})

# Download data -----------------------------------------------------------

finnish_deaths <-
  pxweb_get_data(
    url = paths$input$statfinurl,
    query = list(
      timeperiod_y = "*",
      sukupuoli_9_20180101 = cnst$sexes,
      ikaryhma_10_20180101 = cnst$ages,
      contentscode = "kuol-vm11"
    ),
    column.name.type = "text",
    variable.value.type = "text"
  ) |>
  transmute(
    year = as.integer(Year),
    age = as.integer(Age),
    sex = Sex,
    deaths = as.numeric(Deaths)
  )

# Export ------------------------------------------------------------------

write_csv(finnish_deaths, file = paths$output$deaths)
