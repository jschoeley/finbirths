# Plot observed and forecast regional proportions of Finnish births.
#
# Summarise forecast draws on the proportion scale using the median and
# pointwise 10th and 90th percentiles, with one facet per maakunta.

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
  births = "./dat/fertility/fertility-download-births-year_region.csv",
  forecast = "./out/fertility-forecast-birthshares-year_region_sim.csv",
  config.yaml = "./cfg/config.yaml",
  global_objects.R = "./src/_global_objects.R"
)
paths$output <- list(
  plot = "./out/fertility-forecast-birthshares-year_region_sim.svg"
)

# global configuration
config <- read_yaml(paths$input$config.yaml)

# global objects and functions
source(paths$input$global_objects.R)

# constants specific to this analysis
cnst <- within(list(), {
  regions <- unlist(config$regions)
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
    lower = quantile(share, 0.1),
    upper = quantile(share, 0.9),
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
    x = "Year",
    y = "Proportion of births",
    colour = NULL,
    caption = paste(
      "Source: Statistics Finland, table 12dy; compositional random-walk forecasts.",
      "Median and pointwise 80% interval; regional y-scales. Boundaries: 1 January 2026."
    )
  ) +
  MyGGplotTheme() +
  theme(legend.position = "bottom")

# Export ------------------------------------------------------------------

ExportSVG(
  plot_forecast_regioncomposition,
  paths$output$plot,
  width = config$figspec$dimensions$width,
  height = 220
)
