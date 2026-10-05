# Download Finnish age-specific fertility rates by year and age of mother.
#
# Query Statistics Finland table 12ds. Preserve rates per 1,000 women and
# five-year age labels for compatibility with forecast_birthrates_by_year_agegroup.R.

# Init --------------------------------------------------------------------

library(dplyr)
library(pxweb)
library(readr)

# Constants ---------------------------------------------------------------

# input and output paths
setwd(".")
paths <- list()
paths$input <- list(
  statfinurl = paste0(
    "https://pxdata.stat.fi/PxWeb/api/v1/en/",
    "StatFin/synt/12ds.px"
  )
)
paths$output <- list(
  asfrs = "./dat/fertility/fertility-download-birthrates-year_age.csv"
)

# constants specific to this analysis
cnst <- within(list(), {
  ages <- c("15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49")
})

# Download data -----------------------------------------------------------

cat("Download ASFRs.\n")

finnish_asfrs <-
  pxweb_get_data(
    url = paths$input$statfinurl,
    query = list(
      "timeperiod_y" = "*", # all available years
      "ikaryhma_10_20180101" = cnst$ages, # maternal age
      "contentscode" = "fr"
    ),
    column.name.type = "text",
    variable.value.type = "text"
  ) |>
  transmute(
    year = as.integer(Year),
    age = `Age of mother`,
    asfr = as.numeric(`Fertility rate`)
  )

# Export ------------------------------------------------------------------

# export results of analysis
write_csv(finnish_asfrs, file = paths$output$asfrs)
