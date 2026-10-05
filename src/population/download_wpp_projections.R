# Download Finland's WPP 2024 medium-variant demographic indicators.
#
# Extract the required years from the UN bulk CSV without changing its columns
# or units. Include the following January for end-of-year population alignment.

# Init --------------------------------------------------------------------

library(yaml)
library(dplyr)
library(readr)

# Constants ---------------------------------------------------------------

setwd(".")
paths <- list()
paths$input <- list(config.yaml = "./cfg/config.yaml")
paths$output <- list(
  tmp = "./tmp/WPP2024_Demographic_Indicators_Medium.csv.gz",
  data = "./dat/population/wpp2024_demographic_indicators_medium_finland.csv",
  metadata = "./dat/population/wpp2024_demographic_indicators_medium_finland.yaml"
)
config <- read_yaml(paths$input$config.yaml)
cnst <- within(list(), {
  years <- seq.int(config$forecast$jumpoff, config$forecast$target + 1)
  url <- paste0(
    "https://population.un.org/wpp/assets/Excel%20Files/",
    "1_Indicator%20(Standard)/CSV_FILES/",
    "WPP2024_Demographic_Indicators_Medium.csv.gz"
  )
})

# Download and extract ----------------------------------------------------

dir.create(dirname(paths$output$tmp), recursive = TRUE, showWarnings = FALSE)
dir.create(dirname(paths$output$data), recursive = TRUE, showWarnings = FALSE)
options(timeout = max(300, getOption("timeout")))
download.file(cnst$url, paths$output$tmp, mode = "wb")
wpp <- read_csv_chunked(
  paths$output$tmp,
  callback = DataFrameCallback$new(function(data, pos) {
    filter(data, LocID == 246, Time %in% cnst$years)
  }),
  chunk_size = 100000,
  col_types = cols(.default = col_character(), LocID = col_integer(),
                   Time = col_integer(), TPopulation1Jan = col_double(),
                   Births = col_double(), Deaths = col_double(),
                   NetMigrations = col_double()),
  progress = FALSE
) |>
  arrange(Time)
stopifnot(
  nrow(wpp) == length(cnst$years),
  !anyDuplicated(wpp$Time),
  setequal(wpp$Time, cnst$years),
  all(wpp$ISO3_code == "FIN"),
  all(wpp$Location == "Finland"),
  all(wpp$Variant == "Medium"),
  all(is.finite(as.matrix(select(wpp, TPopulation1Jan, Births, Deaths,
                               NetMigrations)))),
  all(wpp$TPopulation1Jan > 0),
  all(wpp$Births >= 0),
  all(wpp$Deaths >= 0)
)

# Export ------------------------------------------------------------------

write_csv(wpp, paths$output$data)
write_yaml(list(
  source = "United Nations, World Population Prospects 2024",
  url = cnst$url,
  downloaded_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
  release = 2024,
  variant = "Medium",
  location = "Finland",
  location_id = 246,
  years = range(cnst$years),
  units = list(TPopulation1Jan = "thousands of persons",
               Births = "thousands of live births",
               Deaths = "thousands of deaths",
               NetMigrations = "thousands of net international migrants"),
  timing = list(TPopulation1Jan = "1 January of Time",
                Births = "calendar year Time",
                Deaths = "calendar year Time",
                NetMigrations = "calendar year Time"),
  population_alignment = "31 December year y corresponds to WPP 1 January y+1"
), paths$output$metadata)
unlink(paths$output$tmp)
