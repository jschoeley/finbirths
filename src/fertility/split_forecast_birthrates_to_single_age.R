# Split forecast 5-year age-group ASFRs into single ages
# using Quadratic Optimization (QO) as proposed in:
#
# Grigoriev, P., Michalski, A. I., Gorlishchev, V. P., Jdanov, D. A.,
# & Shkolnikov, V. M. (2018). New methods for estimating detailed fertility
# schedules from abridged data. Max Planck Institute for Demographic Research:
# Rostock, Germany.
#
# code of QOSplit function from:
#
# Michalski, A. I., Grigoriev, P., & Gorlischev, V. (2018). R programs for
# splitting abridged fertility data into a fine grid of ages using the quadratic
# optimization method. MPIDR Technical Report TR-2018-002. Rostock.
# Available at http://www.demogr.mpg.de/tr-2018-002.

# Init --------------------------------------------------------------------

library(yaml)
library(readr)
library(dplyr)
library(quadprog)
library(ggplot2)

# Constants ---------------------------------------------------------------

# input and output paths
setwd(".")
paths <- list()
paths$input <- list(
  global = "./src/_global_objects.R",
  QOSplit = "./src/fertility/QOSplit.R",
  forecast_asfrs_5 = "./out/fertility-forecast-birthrates-year_agegroup_sim.csv"
)
paths$output <- list(
  forecast_asfrs_1 = "./out/fertility-forecast-birthrates-year_age_sim.csv",
  plot_asfrs_1 = "./out/fertility-forecast-birthrates-year_age_sim.svg"
)

config <- read_yaml("./cfg/config.yaml")

source(paths$input$global)
source(paths$input$QOSplit)

# constants specific to this analysis
cnst <- within(list(), {
  age_groups <- c(15, 20, 25, 30, 35, 40, 45)
  age_widths <- c(5, 5, 5, 5, 5, 5, 5)
})

# Load forecast ASFRs -----------------------------------------------------

asfrs_5 <- read_csv(paths$input$forecast_asfrs_5)

# Split ASFRs -------------------------------------------------------------

cat("Split ASFRs into single ages\n")

# split all years and simulations
asfrs_1 <-
  asfrs_5 |>
  group_by(h, sim) |>
  group_modify(
    ~ {
      QOSplit(
        Fx = .x$asfr,
        L = cnst$age_groups,
        AgeInt = cnst$age_widths
      ) |>
        rename(age = Age, asfr = ASFR)
    }
  ) |>
  ungroup()

plot_draws <- filter(asfrs_1, h %in% c(1, 10, 20))
forecast_summary <- plot_draws |>
  group_by(h, age) |>
  SummariseForecast("asfr", config$figspec$forecast$probs)
forecast_paths <- filter(plot_draws, sim <= config$figspec$forecast$npaths)
asfr_ungrouped_plot <- ggplot(forecast_summary, aes(age, median)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), fill = config$figspec$colors$forecast$pi) +
  geom_line(data = forecast_paths, aes(age, asfr, group = sim),
            colour = config$figspec$colors$forecast$median, alpha = 0.3, linewidth = 0.2) +
  geom_line(colour = config$figspec$colors$forecast$median, linewidth = 0.5) +
  facet_wrap(~h, ncol = 1) +
  labs(
    x = "Age", y = "Births per person-year",
    caption = paste(
      "Source: Statistics Finland, table 12ds; PPS forecasts using pfs.",
      "Single ages: quadratic optimization (Michalski et al., 2018).",
      ForecastLabel(config), sep = "\n"
    )
  ) +
  MyGGplotTheme()

# Export ------------------------------------------------------------------

# export results of analysis
write_csv(asfrs_1, file = paths$output$forecast_asfrs_1)
ExportSVG(asfr_ungrouped_plot, paths$output$plot_asfrs_1)
