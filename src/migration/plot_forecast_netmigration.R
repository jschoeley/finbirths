# Plot observed Finnish international net migration and its Markov-shock forecast.
#
# Summarise Markov-shock forecast paths using
# the median, pointwise 80% prediction interval, and ten paths by age and sex.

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
  netmigration = "./dat/migration/finnish_netmigration_by_age_year_sex.csv",
  forecast = "./out/migration-forecast-netmigration-agegroup_sex.csv",
  config.yaml = "./cfg/config.yaml",
  global_objects.R = "./src/_global_objects.R"
)
paths$output <- list(
  plot = "./out/migration-forecast-netmigration-agegroup_sex.svg"
)

# global configuration
config <- read_yaml(paths$input$config.yaml)

# global objects and functions
source(paths$input$global_objects.R)

# constants specific to this analysis
cnst <- within(list(), {
  age_groups <- c(
    paste(seq(0, 70, 5), seq(4, 74, 5), sep = " - "),
    "75 -"
  )
  age_labels <- c(age_groups[-length(age_groups)], "75+")
  sexes <- c("Male", "Female")
})

# Prepare observed series and forecast summaries --------------------------

observed <- read_csv(paths$input$netmigration, show_col_types = FALSE) |>
  filter(year <= config$forecast$jumpoff) |>
  mutate(
    age = factor(
      age,
      levels = cnst$age_groups,
      labels = cnst$age_labels
    ),
    sex = recode(sex, Males = "Male", Females = "Female"),
    sex = factor(sex, levels = cnst$sexes)
  )

draws <- read_csv(paths$input$forecast, show_col_types = FALSE) |>
  mutate(
    age = factor(
      age,
      levels = cnst$age_groups,
      labels = cnst$age_labels
    ),
    sex = recode(sex, Males = "Male", Females = "Female"),
    sex = factor(sex, levels = cnst$sexes)
  )

forecast <- draws |>
  group_by(year, age, sex) |>
  SummariseForecast("netmigration", config$figspec$forecast$probs)
forecast_paths <- filter(draws, sim <= config$figspec$forecast$npaths)

stopifnot(
  !anyNA(observed),
  !anyNA(forecast),
  !anyDuplicated(observed[c("year", "age", "sex")]),
  !anyDuplicated(forecast[c("year", "age", "sex")]),
  all(table(observed$year, observed$sex) == length(cnst$age_groups)),
  all(table(forecast$year, forecast$sex) == length(cnst$age_groups))
)

# Anchor forecast lines and ribbons at the observed jump-off values.
jumpoff <- observed |>
  filter(year == config$forecast$jumpoff) |>
  transmute(
    year,
    age,
    sex,
    median = netmigration,
    lower = netmigration,
    upper = netmigration
  )

forecast <- bind_rows(jumpoff, forecast) |>
  arrange(age, sex, year)
forecast_paths <- bind_rows(
  forecast_paths,
  bind_rows(lapply(seq_len(config$figspec$forecast$npaths), function(sim) {
    observed |> filter(year == config$forecast$jumpoff) |> mutate(sim = sim)
  }))
)

# Plot --------------------------------------------------------------------

plot_forecast_netmigration <-
  ggplot() +
  geom_hline(yintercept = 0, colour = "grey60", linetype = "dotted") +
  geom_ribbon(
    data = forecast,
    aes(x = year, ymin = lower, ymax = upper, fill = sex),
    alpha = 0.2
  ) +
  geom_line(
    data = forecast_paths,
    aes(year, netmigration, colour = sex, group = interaction(sex, sim)),
    alpha = 0.3, linewidth = 0.2
  ) +
  geom_line(
    data = observed,
    aes(
      x = year,
      y = netmigration,
      colour = sex,
      linetype = "Observed"
    ),
    linewidth = 0.4
  ) +
  geom_line(
    data = forecast,
    aes(
      x = year,
      y = median,
      colour = sex,
      linetype = "Forecast median"
    ),
    linewidth = 0.4
  ) +
  geom_vline(
    xintercept = config$forecast$jumpoff,
    colour = "grey60",
    linetype = "dotted"
  ) +
  facet_wrap(~age, ncol = 4, scales = "free_y", labeller = label_both) +
  scale_colour_manual(values = unlist(config$figspec$colors$sex)) +
  scale_fill_manual(values = unlist(config$figspec$colors$sex)) +
  scale_linetype_manual(
    values = c("Observed" = "solid", "Forecast median" = "dashed")
  ) +
  labs(
    x = "Year",
    y = "Net migration",
    colour = "Sex",
    fill = "Sex",
    linetype = NULL,
    caption = paste(
      "Source: Statistics Finland, table 11a7; Markov-shock forecasts.",
      ForecastLabel(config), sep = "\n"
    )
  ) +
  MyGGplotTheme() +
  theme(legend.position = "bottom")

# Export ------------------------------------------------------------------

ExportSVG(
  plot_forecast_netmigration,
  paths$output$plot,
  width = config$figspec$dimensions$width,
  height = 200
)
