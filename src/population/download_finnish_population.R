# Download Finnish year-end population by single age, year, and sex.
#
# Query Statistics Finland table 11rd using pxweb.

# Init --------------------------------------------------------------------

library(dplyr)
library(pxweb)
library(readr)

# Constants ---------------------------------------------------------------

# input and output paths
setwd(".")
paths <- list()
paths$input <- list(
  statfinurl = "https://pxdata.stat.fi/PxWeb/api/v1/en/StatFin/vaerak/11rd.px"
)
paths$output <- list(
  population = "./dat/population/finnish_population_by_age_year_sex.csv"
)

# constants specific to this analysis
cnst <- within(list(), {
  ages <- sprintf("%03d", 0:112)
  sexes <- c("1", "2")
})

# Download data -----------------------------------------------------------

finnish_population <-
  pxweb_get_data(
    url = paths$input$statfinurl,
    query = list(
      timeperiod_y = "*",
      sukupuoli_9_20180101 = cnst$sexes,
      ikaryhma_10_20180101 = cnst$ages,
      contentscode = "vaerak-vaesto"
    ),
    column.name.type = "text",
    variable.value.type = "text"
  ) |>
  transmute(
    year = as.integer(Year),
    age = as.integer(Age),
    sex = Sex,
    population = as.numeric(`Population 31 Dec`)
  )

# Export ------------------------------------------------------------------

write_csv(finnish_population, file = paths$output$population)
