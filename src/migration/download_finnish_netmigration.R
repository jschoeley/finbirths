# Download Finnish international net migration by age group, year, and sex.
#
# Query Statistics Finland table 11a7 for the whole country. Net migration
# is immigration minus emigration; internal migration is excluded.

# Init --------------------------------------------------------------------

library(dplyr)
library(pxweb)
library(readr)

# Constants ---------------------------------------------------------------

# input and output paths
setwd(".")
paths <- list()
paths$input <- list(
  statfinurl = "https://pxdata.stat.fi/PxWeb/api/v1/en/StatFin/muutl/11a7.px"
)
paths$output <- list(
  netmigration = "./dat/migration/finnish_netmigration_by_age_year_sex.csv"
)

# constants specific to this analysis
cnst <- within(list(), {
  ages <- c(paste(seq(0, 70, 5), seq(4, 74, 5), sep = "-"), "75-")
  sexes <- c("1", "2")
})

# Download data -----------------------------------------------------------

finnish_netmigration <-
  pxweb_get_data(
    url = paths$input$statfinurl,
    query = list(
      alue_23_20260101 = "SSS",
      timeperiod_y = "*",
      sukupuoli_9_20180101 = cnst$sexes,
      ikaryhma_10_20180101 = cnst$ages,
      contentscode = "muutl-vm4142"
    ),
    column.name.type = "text",
    variable.value.type = "text"
  ) |>
  transmute(
    year = as.integer(Year),
    age = Age,
    sex = Sex,
    netmigration = as.numeric(`Net migration`)
  )

# Export ------------------------------------------------------------------

write_csv(finnish_netmigration, file = paths$output$netmigration)
