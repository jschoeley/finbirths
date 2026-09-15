# Download Finnish live births by year and region (maakunta).
#
# Query Statistics Finland table 12dy with its built-in region aggregation.
# The entire series uses the regional division of 1 January 2026.

# Init --------------------------------------------------------------------

library(dplyr)
library(pxweb)
library(readr)

# Constants ---------------------------------------------------------------

# input and output paths
setwd(".")
paths <- list()
paths$input <- list(
  statfinurl = "https://pxdata.stat.fi/PxWeb/api/v1/en/StatFin/synt/12dy.px"
)
paths$output <- list(
  births = "./dat/fertility/finnish_births_by_year_region.csv"
)

# constants specific to this analysis
# A JSON query is needed to select the server-side aggregation with pxweb.
cnst <- within(list(), {
  query <- '{
    "query": [
      {
        "code": "timeperiod_y",
        "selection": {"filter": "all", "values": ["*"]}
      },
      {
        "code": "alue_23_20260101",
        "selection": {
          "filter": "agg:_Regions 2026.agg",
          "values": ["MK01", "MK02", "MK04", "MK05", "MK06", "MK07",
                     "MK08", "MK09", "MK10", "MK11", "MK12", "MK13",
                     "MK14", "MK15", "MK16", "MK17", "MK18", "MK19", "MK21"]
        }
      },
      {
        "code": "contentscode",
        "selection": {"filter": "item", "values": ["synt-vm01"]}
      }
    ],
    "response": {"format": "json"}
  }'
})

# Download data -----------------------------------------------------------

# Keep region codes: pxweb's base metadata only lists municipalities,
# so converting aggregated region codes to value labels is not supported.
finnish_births <-
  pxweb_get_data(
    url = paths$input$statfinurl,
    query = cnst$query,
    column.name.type = "text",
    variable.value.type = "code"
  ) |>
  transmute(
    year = as.integer(Year),
    region = Area,
    births = as.numeric(`Live births`)
  )

# Export ------------------------------------------------------------------

write_csv(finnish_births, file = paths$output$births)
