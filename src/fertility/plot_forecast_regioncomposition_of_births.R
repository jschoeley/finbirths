# Plot observed and forecast regional proportions of Finnish births.
#
# Summarise forecast draws on the proportion scale using the median and
# pointwise 2.5th and 97.5th percentiles, with one facet per maakunta.

# Init --------------------------------------------------------------------

library(yaml)
library(dplyr)
library(readr)
library(ggplot2)

# Constants ---------------------------------------------------------------

# input and output paths
setwd(".")
paths <- list()
paths$input <- list(
  births = "./dat/fertility/fertility-download-births-region_year.csv",
  forecast = "./out/fertility-forecast-birth_share-region.csv",
  config.yaml = "./cfg/config.yaml",
  global_objects.R = "./src/_global_objects.R"
)
paths$output <- list(
  plot = "./out/fertility-forecast-birth_share-region.pdf"
)

# global configuration
config <- read_yaml(paths$input$config.yaml)

# global objects and functions
source(paths$input$global_objects.R)

# constants specific to this analysis
cnst <- within(list(), {
  regions <- c(
    MK01 = "Uusimaa",
    MK02 = "Southwest Finland",
    MK04 = "Satakunta",
    MK05 = "Kanta-Häme",
    MK06 = "Pirkanmaa",
    MK07 = "Päijät-Häme",
    MK08 = "Kymenlaakso",
    MK09 = "South Karelia",
    MK10 = "South Savo",
    MK11 = "North Savo",
    MK12 = "North Karelia",
    MK13 = "Central Finland",
    MK14 = "South Ostrobothnia",
    MK15 = "Ostrobothnia",
    MK16 = "Central Ostrobothnia",
    MK17 = "North Ostrobothnia",
    MK18 = "Kainuu",
    MK19 = "Lapland",
    MK21 = "Åland"
  )
})

# Prepare observed shares and forecast summaries ---------------------------

observed <- read_csv(paths$input$births) |>
  filter(year <= config$forecast$jumpoff) |>
  group_by(year) |>
  mutate(share = births / sum(births)) |>
  ungroup()

forecast <- read_csv(paths$input$forecast) |>
  group_by(year, region) |>
  summarise(
    median = median(share),
    lower = quantile(share, 0.025),
    upper = quantile(share, 0.975),
    .groups = "drop"
  )

# Anchor the forecast line and ribbon at the observed jump-off composition.
jumpoff <- observed |>
  filter(year == config$forecast$jumpoff) |>
  transmute(year, region, median = share, lower = share, upper = share)

forecast <- bind_rows(jumpoff, forecast) |>
  arrange(region, year)

# Plot --------------------------------------------------------------------

plot_forecast_regioncomposition <-
  ggplot() +
  geom_ribbon(
    data = forecast,
    aes(x = year, ymin = lower, ymax = upper),
    fill = config$figspec$colors$forecast$pi
  ) +
  geom_line(
    data = observed,
    aes(x = year, y = share, colour = "Observed"),
    linewidth = 0.4
  ) +
  geom_line(
    data = forecast,
    aes(x = year, y = median, colour = "Forecast median"),
    linewidth = 0.4
  ) +
  geom_vline(
    xintercept = config$forecast$jumpoff,
    colour = "grey60",
    linetype = "dotted"
  ) +
  facet_wrap(
    ~region,
    ncol = 4,
    scales = "free_y",
    labeller = labeller(region = cnst$regions)
  ) +
  scale_y_continuous(labels = function(x) {
    paste0(format(100 * x, trim = TRUE), "%")
  }) +
  scale_colour_manual(
    values = c(
      "Observed" = "black",
      "Forecast median" = config$figspec$colors$forecast$median
    ),
    breaks = c("Observed", "Forecast median")
  ) +
  labs(
    title = "Regional composition of Finnish births",
    subtitle = "Forecast median and pointwise 95% prediction interval; regional y-axis scales",
    x = "Year",
    y = "Proportion of births",
    colour = NULL,
    caption = "Source: Statistics Finland, table 12dy. Regional boundaries: 1 January 2026."
  ) +
  MyGGplotTheme() +
  theme(legend.position = "bottom")

# Export ------------------------------------------------------------------

ggsave(
  filename = paths$output$plot,
  plot = plot_forecast_regioncomposition,
  width = config$figspec$dimensions$width,
  height = 220,
  units = "mm"
)
