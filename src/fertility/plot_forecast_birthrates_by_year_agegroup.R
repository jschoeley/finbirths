# Plot forecast and observed Finnish age-group fertility rates.
#
# Read saved PPS forecast paths and observed Statistics Finland rates.
# Convert observed rates to births per person-year and show up to 250 paths.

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

asfrs_plot <- rbind(obs_asfrs, sim_asfrs_plot)

# Plot --------------------------------------------------------------------

plot_asfrs_forecast_obs <-
  ggplot(asfrs_plot, aes(x = year, y = asfr)) +
  geom_line(
    data = subset(asfrs_plot, model == "PPS" & sim <= 250),
    aes(group = sim),
    alpha = 0.035
  ) +
  geom_point(
    data = subset(asfrs_plot, model == "observed"),
    size = 0.2
  ) +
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
    caption = "Source: Statistics Finland, table 12ds; PPS forecasts using pfs (up to 250 paths shown)."
  ) +
  MyGGplotTheme()

# Export ------------------------------------------------------------------

ExportSVG(
  plot_asfrs_forecast_obs,
  paths$output$plot,
  width = config$figspec$dimensions$width,
  height = 180
)
