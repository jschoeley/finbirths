# Plot forecast and observed Finnish age-group fertility rates.
#
# Read saved PPS forecast paths and observed Statistics Finland rates.
# Convert observed rates to births per person-year; show median, 80% interval,
# and ten coherent forecast paths.

# Init --------------------------------------------------------------------

library(yaml)
library(dplyr)
library(readr)
library(ggplot2)

# Constants ---------------------------------------------------------------

setwd(".")
paths <- list()
paths$input <- list(
  observed = "./dat/fertility/fertility-download-birthrates-year_age.csv",
  forecast = "./out/fertility-forecast-birthrates-year_agegroup_sim.csv",
  config.yaml = "./cfg/config.yaml",
  global_objects.R = "./src/_global_objects.R"
)
paths$output <- list(
  plot = "./out/fertility-forecast-birthrates-year_agegroup_sim.svg"
)
config <- read_yaml(paths$input$config.yaml)
source(paths$input$global_objects.R)
cnst <- within(list(), {
  asfr_scaler <- 1e-3
})

# Prepare data for plotting -----------------------------------------------

cat("Plot ASFR forecast.\n")

sim_asfrs_plot <- read_csv(paths$input$forecast) |>
  mutate(
    year = h + config$forecast$jumpoff,
    model = "PPS",
    age = case_when(
      age == 15 ~ "15 - 19",
      age == 20 ~ "20 - 24",
      age == 25 ~ "25 - 29",
      age == 30 ~ "30 - 34",
      age == 35 ~ "35 - 39",
      age == 40 ~ "40 - 44",
      age == 45 ~ "45 - 49"
    )
  ) |>
  select(-c(h)) |>
  relocate(year, age, model, sim, asfr)

obs_asfrs <- read_csv(paths$input$observed) |>
  mutate(asfr = asfr * cnst$asfr_scaler, model = "observed", sim = NA) |>
  relocate(year, age, model, sim, asfr)

forecast_summary <- sim_asfrs_plot |>
  group_by(year, age) |>
  SummariseForecast("asfr", config$figspec$forecast$probs)
forecast_paths <- filter(sim_asfrs_plot, sim <= config$figspec$forecast$npaths)

# Plot --------------------------------------------------------------------

plot_asfrs_forecast_obs <-
  ggplot() +
  geom_ribbon(
    data = forecast_summary, aes(year, ymin = lower, ymax = upper),
    fill = config$figspec$colors$forecast$pi
  ) +
  geom_line(
    data = forecast_paths, aes(year, asfr, group = sim),
    colour = config$figspec$colors$forecast$median, alpha = 0.3, linewidth = 0.2
  ) +
  geom_line(
    data = forecast_summary, aes(year, median),
    colour = config$figspec$colors$forecast$median, linewidth = 0.5
  ) +
  geom_point(data = obs_asfrs, aes(year, asfr), size = 0.2) +
  facet_wrap(~age, nrow = 4) +
  geom_vline(
    xintercept = 2025,
    color = "darkgrey",
    linetype = "dotted"
  ) +
  scale_x_continuous(
    breaks = seq(1990, 2050, by = 10),
    labels = seq(1990, 2050, by = 10)
  ) +
  labs(
    x = "Year",
    y = "Births per person-year",
    caption = paste("Source: Statistics Finland, table 12ds; PPS forecasts using pfs.",
                    ForecastLabel(config), sep = "\n")
  ) +
  MyGGplotTheme()

# Export ------------------------------------------------------------------

ExportSVG(
  plot_asfrs_forecast_obs,
  paths$output$plot,
  width = config$figspec$dimensions$width,
  height = 180
)
